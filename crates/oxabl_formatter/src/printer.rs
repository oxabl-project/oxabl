//! Layout printer (U4 / R5): a source-order walk of the AST that reindents each
//! source line to its structural block depth, places own-line comments at the
//! right depth from the [`CommentMap`], and applies the in-place token rules
//! (`end_with_type`), while emitting identifiers, literals, and comment bodies
//! **verbatim from source** (R5.2 — the core anti-mangle guarantee).
//!
//! ## Emit mechanism (Fable finding 4, generalized)
//!
//! Rather than reconstruct each statement token-by-token, the printer works at
//! **line granularity**: every physical source line is preserved, its *leading
//! whitespace* is rewritten and its content takes the in-place token rules. A
//! line's indentation comes from the innermost AST node governing it:
//!
//! - a line on which a statement **starts** takes that statement's block depth
//!   (the shallowest, if several start there — the leading token belongs to the
//!   outermost);
//! - a **continuation** line (no statement starts on it) is shifted by the same
//!   delta as the first line of the innermost statement covering it, preserving
//!   the author's intra-statement alignment;
//! - an **own-line comment** line takes the depth attachment assigned it
//!   (leading → the led node's depth; dangling → the block's body depth).
//!
//! A property's `GET():` / `SET(...):` head is a continuation line of the
//! `DEFINE PROPERTY`, so it keeps the author's alignment. The accessor's body
//! goes one level below the column of that head, and its `END GET.` /
//! `END SET.` to the column of the head.
//!
//! This is generic over *every* `StatementKind` with no per-construct emitter,
//! preserves existing intra-statement line breaks by construction (the
//! no-movement boundary), and makes interior/trailing comments a non-event —
//! they ride along inside their line's verbatim content. It is idempotent: a
//! second pass finds every start line already at its target depth, so the delta
//! is zero and nothing moves.

use std::collections::HashMap;

use oxabl_ast::{AstPools, NodeId, Statement, StatementKind};
use oxabl_lexer::{Kind, Token, tokenize};
use oxabl_style::StyleGuide;

use crate::attach::CommentMap;
use crate::ir::LineBuf;
use crate::keywords;
use crate::punctuation;
use crate::tree::{children_with_deltas, is_prefix_wrapper, property_accessors, typed_end_keyword};

/// A physical source line with its measured leading indent and content
/// (leading whitespace and line terminator stripped).
struct SrcLine {
    start: usize,
    /// Byte offset where the content (after leading whitespace) begins.
    content_start: usize,
    leading_cols: usize,
    content: String,
}

/// Split `source` into physical lines, measuring each line's leading-indent
/// width (spaces count 1, tabs count `size`) and stripping the terminator.
///
/// Only `\n` ends a line, as in the lexer, which reads `\r` as whitespace. A
/// run of `\r` before the `\n` is part of the terminator: a `\r` kept at the
/// end of the content would join the emitted line ending into a new `\r\n`,
/// and a second pass would read the line differently. A leading `\r` is
/// leading whitespace of no width, so a line of only whitespace is blank.
fn split_lines(source: &str, size: usize) -> Vec<SrcLine> {
    let bytes = source.as_bytes();
    let n = bytes.len();
    let mut lines = Vec::new();
    let mut i = 0;
    while i < n {
        let mut j = i;
        while j < n && bytes[j] != b'\n' {
            j += 1;
        }
        let mut end = j;
        while end > i && bytes[end - 1] == b'\r' {
            end -= 1;
        }
        let mut k = i;
        let mut cols = 0;
        while k < end {
            match bytes[k] {
                b' ' => {
                    cols += 1;
                    k += 1;
                }
                b'\t' => {
                    cols += size;
                    k += 1;
                }
                b'\r' => k += 1,
                _ => break,
            }
        }
        lines.push(SrcLine {
            start: i,
            content_start: k,
            leading_cols: cols,
            content: source[k..end].to_string(),
        });
        i = j + 1;
    }
    lines
}

/// A computed property accessor by line, with the depth the printer's walk
/// gives its body statements.
struct AccessorLines {
    head: usize,
    head_line: usize,
    colon_line: usize,
    end_line: usize,
    body_depth: usize,
    /// First line of the `DEFINE PROPERTY` statement.
    property_line: usize,
    /// The head, or the `END`, is the first code token on its line, so it
    /// governs the line's indent.
    head_leads: bool,
    end_leads: bool,
}

/// Is the token at `offset` the first code token on its line?
fn leads_line(toks: &[Token], line_starts: &[usize], offset: usize) -> bool {
    let at = toks.partition_point(|t| (t.start as usize) < offset);
    toks[..at]
        .iter()
        .rev()
        .find(|t| t.kind != Kind::Comment)
        .is_none_or(|t| {
            line_index(line_starts, (t.end as usize).saturating_sub(1))
                < line_index(line_starts, offset)
        })
}

fn line_index(line_starts: &[usize], offset: usize) -> usize {
    if line_starts.is_empty() {
        return 0;
    }
    line_starts
        .partition_point(|&s| s <= offset)
        .saturating_sub(1)
}

/// Recursively record, per line: the shallowest statement starting on it
/// (`starter`), the deepest statement covering it (`cover`, carrying that
/// statement's depth and first line for the continuation delta), each node's
/// depth, and the last line + type keyword of every typed block (for
/// `end_with_type`).
#[allow(clippy::too_many_arguments)]
fn collect(
    pools: &AstPools,
    stmt: &Statement,
    depth: usize,
    line_starts: &[usize],
    starter: &mut [Option<usize>],
    cover: &mut [Option<(usize, usize)>],
    depth_of: &mut HashMap<NodeId, usize>,
    typed_ends: &mut Vec<(usize, &'static str)>,
    block_ends: &mut Vec<(usize, usize)>,
    head_depth: &mut HashMap<NodeId, usize>,
    accessors: &mut Vec<AccessorLines>,
    colons: &mut Option<Vec<usize>>,
    source: &str,
    toks: &[Token],
) {
    let fl = line_index(line_starts, stmt.span.start as usize);
    let ll = line_index(line_starts, (stmt.span.end.saturating_sub(1)) as usize);
    depth_of.insert(stmt.id, depth);
    starter[fl] = Some(starter[fl].map_or(depth, |e| e.min(depth)));
    for slot in cover[fl..=ll].iter_mut() {
        match slot {
            Some((d, _)) if *d >= depth => {}
            _ => *slot = Some((depth, fl)),
        }
    }
    if let Some(colons) = colons {
        colons.extend(punctuation::header_colon(pools, stmt, source, toks));
    }
    if let Some(ty) = typed_end_keyword(&stmt.kind) {
        typed_ends.push((ll, ty));
    }
    for a in property_accessors(pools, stmt, toks) {
        if let Some(colons) = colons {
            colons.push(a.colon);
        }
        accessors.push(AccessorLines {
            head: a.head,
            head_line: line_index(line_starts, a.head),
            colon_line: line_index(line_starts, a.colon),
            end_line: line_index(line_starts, a.end),
            body_depth: depth + 1,
            property_line: fl,
            head_leads: leads_line(toks, line_starts, a.head),
            end_leads: leads_line(toks, line_starts, a.end),
        });
    }
    // A statement starts its own line when the token before it (comments aside)
    // ends on an earlier line, e.g. the `THEN` of a `WHEN` branch.
    let starts_own_line = |s: &Statement| {
        let at = toks.partition_point(|t| t.start < s.span.start);
        toks[..at]
            .iter()
            .rev()
            .find(|t| t.kind != Kind::Comment)
            .is_some_and(|t| {
                line_index(line_starts, (t.end as usize).saturating_sub(1))
                    < line_index(line_starts, s.span.start as usize)
            })
    };
    if let Some(children) = children_with_deltas(pools, &stmt.kind, &starts_own_line) {
        // A block's closing `END` line is a structural line that must snap to the
        // block's own depth, not delta-preserve like an intra-statement
        // continuation. Prefix wrappers (`IF … THEN`, `ELSE`, a label, `ON …`)
        // are excluded: they have no closer of their own, so their "last line"
        // is just their branch's last physical line — which, for a wrapped
        // multi-line non-block branch, must keep its continuation indent rather
        // than be snapped to the wrapper's depth (issue #98).
        // A property has no closer of its own either: each computed accessor
        // owns an `END`, which the accessor pass in `print` places.
        if !is_prefix_wrapper(&stmt.kind) && !matches!(stmt.kind, StatementKind::Property { .. }) {
            block_ends.push((ll, depth));
        }
        // Each child nests by its own delta: normally +1, but a prefix wrapper
        // (`IF … THEN`, `ELSE`, a label, `ON …`) contributes 0 for a branch that
        // is itself a self-delimiting block or an else-if (the block's own
        // `DO:`/`END` supplies the level), so `IF x THEN DO:` is one level, not
        // two — while a leaf or a THEN-nested bare `IF` still gets its +1.
        let is_case = matches!(stmt.kind, StatementKind::Case { .. });
        for (ch, delta) in children {
            if is_case {
                head_depth.insert(ch.id, depth + 1);
            }
            collect(
                pools,
                ch,
                depth + delta,
                line_starts,
                starter,
                cover,
                depth_of,
                typed_ends,
                block_ends,
                head_depth,
                accessors,
                colons,
                source,
                toks,
            );
        }
    }
}

/// Insert the block-type keyword after a bare closing `END` on `content`, or
/// return `None` if the `END` is already typed or absent (idempotent). The
/// keyword takes the case the style names, and under `Preserve` the case of the
/// `END` it follows.
fn apply_end_type(content: &str, ty: &str, style: &StyleGuide) -> Option<String> {
    let toks = tokenize(content);
    let end_idx = toks.iter().rposition(|t| t.kind == Kind::End)?;
    let end_tok = &toks[end_idx];
    if let Some(nt) = toks.get(end_idx + 1) {
        // Already typed (e.g. `END PROCEDURE`) → nothing to do.
        if nt.slice(content).eq_ignore_ascii_case(ty) {
            return None;
        }
    }
    let ty = match style.keyword_case {
        oxabl_style::KeywordCase::Uppercase => ty.to_ascii_uppercase(),
        oxabl_style::KeywordCase::Lowercase => ty.to_ascii_lowercase(),
        oxabl_style::KeywordCase::Preserve => keywords::case_like(ty, end_tok.slice(content)),
    };
    let at = end_tok.end as usize;
    let mut s = String::with_capacity(content.len() + ty.len() + 1);
    s.push_str(&content[..at]);
    s.push(' ');
    s.push_str(&ty);
    s.push_str(&content[at..]);
    Some(s)
}

/// Print `program` against `source` and the attached comments into a line
/// buffer. Blank-line normalization (U6) and the guard (U7) run afterward.
///
/// Also returns, per source line, its *anchor*: the earlier line whose leading
/// indent its own indent is measured against (the first line of the statement
/// a continuation line belongs to, say), or `None` when its indent does not
/// depend on the leading indent of another line, and the line ending that the
/// flush writes after each line.
pub(crate) fn print(
    source: &str,
    program: &oxabl_parser::Program,
    cmap: &CommentMap,
    style: &StyleGuide,
    toks: &[Token],
) -> (LineBuf, Vec<Option<usize>>, &'static str) {
    let size = style.indent_size.max(1);
    let lines = split_lines(source, size);
    let mut buf = LineBuf::new();
    if lines.is_empty() {
        return (buf, Vec::new(), "\n");
    }

    let line_starts: Vec<usize> = lines.iter().map(|l| l.start).collect();
    let leadings: Vec<usize> = lines.iter().map(|l| l.leading_cols).collect();
    let n = lines.len();

    let mut starter: Vec<Option<usize>> = vec![None; n];
    let mut cover: Vec<Option<(usize, usize)>> = vec![None; n];
    let mut depth_of: HashMap<NodeId, usize> = HashMap::new();
    let mut typed_ends: Vec<(usize, &'static str)> = Vec::new();
    let mut block_ends: Vec<(usize, usize)> = Vec::new();
    let mut head_depth: HashMap<NodeId, usize> = HashMap::new();
    let mut accessors: Vec<AccessorLines> = Vec::new();
    // The header colons, read only when a colon has white space before it.
    let mut colons = punctuation::has_spaced_colon(toks).then(Vec::new);

    for stmt in program.top_level() {
        collect(
            &program.pools,
            stmt,
            0,
            &line_starts,
            &mut starter,
            &mut cover,
            &mut depth_of,
            &mut typed_ends,
            &mut block_ends,
            &mut head_depth,
            &mut accessors,
            &mut colons,
            source,
            toks,
        );
    }

    // Tab-sensitive lines: the compiler expands a TAB inside a quoted literal to
    // the next 8-column stop measured from the *source line start*, so the
    // literal's value depends on every column before it on that line. Record, per
    // line, the byte offset of the last such TAB. A line with one keeps its
    // leading whitespace verbatim (like a protected line), and no edit that
    // changes the line's width before that TAB may be applied.
    let mut tab_at: Vec<Option<usize>> = vec![None; n];
    for t in toks {
        if t.kind != Kind::StringLiteral {
            continue;
        }
        let start = t.start as usize;
        for (i, _) in source.as_bytes()[t.range()]
            .iter()
            .enumerate()
            .filter(|(_, b)| **b == b'\t')
        {
            let at = start + i;
            let li = line_index(&line_starts, at);
            tab_at[li] = tab_at[li].max(Some(at));
        }
    }

    // Protected lines: physical lines that *begin inside* a multi-line token
    // whose interior bytes are significant — a string literal or an
    // `{include}`/preprocessor reference. The line-based reindent would rewrite
    // their leading whitespace, which lands inside the token and trips the
    // semantic guard (#95). Leave them verbatim. A line `l` begins inside token
    // `t` iff `t.start < line_starts[l] < t.end`, i.e. `l` is strictly after the
    // token's first line and no later than its last. Comments are trivia (the
    // guard ignores them), so they keep their existing delta-preserving reindent.
    //
    // The line endings of the lines that begin and end outside a token are
    // normalized to the file's dominant ending at flush. The endings inside a
    // token stay as written, and the guard compares them: an interior `\r\n`
    // in a file that writes `\n` is kept (with its whole `\r` run), and a bare
    // `\n` inside a token in a file that writes `\r\n` bails — fails safe (file
    // returned unchanged), not corrupted. Only the endings that the flush
    // writes choose the dominant ending: the kept ones would otherwise change
    // the choice on the next pass.
    //
    // Fast path: only a token that actually spans a newline can protect a line,
    // and single-line tokens are the overwhelming majority — so gate the two
    // line-index binary searches behind a cheap newline scan of the token's
    // bytes. This keeps the whole scan ~O(source) instead of O(tokens · log lines).
    let src_bytes = source.as_bytes();
    let mut protected: Vec<bool> = tab_at.iter().map(Option::is_some).collect();
    // Lines whose line ending is inside such a token.
    let mut ends_inside = vec![false; n];
    for t in toks {
        if t.kind == Kind::Eof {
            break;
        }
        if t.kind == Kind::Comment || t.end <= t.start {
            continue;
        }
        if !src_bytes[t.range()].contains(&b'\n') {
            continue;
        }
        let sl = line_index(&line_starts, t.start as usize);
        let el = line_index(&line_starts, (t.end as usize) - 1);
        for slot in protected[(sl + 1).min(n)..(el + 1).min(n)].iter_mut() {
            *slot = true;
        }
        for slot in ends_inside[sl.min(n)..el.min(n)].iter_mut() {
            *slot = true;
        }
    }

    let ending = crate::ir::dominant_line_ending(source, &line_starts, &ends_inside);

    // Absolute indent per line from the structural walk. Start-lines snap to
    // their depth; continuation lines delta-preserve the innermost covering
    // statement's alignment.
    let mut indent = vec![0usize; n];
    let mut anchor: Vec<Option<usize>> = vec![None; n];
    for (l, slot) in indent.iter_mut().enumerate() {
        if let Some(d) = starter[l] {
            *slot = d * size;
        } else if let Some((_, fl)) = cover[l] {
            anchor[l] = Some(fl);
            // Shift by what the covering statement's first line actually moves.
            // That line sits at the shallowest depth of any statement starting
            // on it, which is shallower than the statement's own depth when it
            // follows `IF … THEN` or `ELSE` on the same line.
            // A protected first line (tab-sensitive, or starting inside a
            // multi-line string) keeps its indent, so it moves by nothing.
            let first = if protected[fl] {
                leadings[fl]
            } else {
                starter[fl].unwrap_or(0) * size
            };
            let delta = first as isize - leadings[fl] as isize;
            *slot = (leadings[l] as isize + delta).max(0) as usize;
        }
    }
    // Snap block `END` lines to the block's depth (a structural line, not an
    // intra-statement continuation) — but never override a line that a statement
    // actually starts on (e.g. an inline `MESSAGE x. END.`).
    for (ll, d) in block_ends {
        if starter[ll].is_none() {
            indent[ll] = d * size;
            anchor[ll] = None;
        }
    }

    // Own-line comments override to the depth attachment gave them: leading →
    // the led node's depth, dangling → the block's body depth. This corrects the
    // one-off where a comment line sits inside a block's span (so `cover` put it
    // at the block's depth, not the body's).
    //
    // A line a statement *starts* on already carries that statement's structural
    // indent, so a comment that merely shares such a line — a trailing comment
    // like `IF … THEN DO: /* x */`, which attachment may hand back as a *leading*
    // comment of the block body — must not drag the code line to the comment's
    // depth. Skip those lines; the code's indent wins (matching the `block_ends`
    // guard above).
    //
    // The same holds for a comment that follows code which is not a statement of
    // its own, such as `ELSE /* x */` or `WHEN 1 THEN /* x */`: it rides on that
    // line and must not re-indent it.
    let code_before_on_line = |span_start: usize| {
        let at = toks.partition_point(|t| (t.start as usize) < span_start);
        toks[..at]
            .iter()
            .rev()
            .find(|t| t.kind != Kind::Comment)
            .is_some_and(|t| {
                line_index(&line_starts, (t.end as usize).saturating_sub(1))
                    == line_index(&line_starts, span_start)
            })
    };
    // Lines whose indent an own-line comment set from an absolute depth.
    let mut by_comment = vec![false; n];
    let set_comment = |indent: &mut [usize],
                       anchor: &mut [Option<usize>],
                       by_comment: &mut [bool],
                       span_start: usize,
                       span_end: usize,
                       col: usize| {
        let cfl = line_index(&line_starts, span_start);
        if code_before_on_line(span_start) {
            return;
        }
        let cll = line_index(&line_starts, span_end.saturating_sub(1));
        let delta = col as isize - leadings[cfl] as isize;
        for l in cfl..=cll {
            if starter[l].is_some() {
                continue;
            }
            indent[l] = (leadings[l] as isize + delta).max(0) as usize;
            anchor[l] = (l != cfl).then_some(cfl);
            by_comment[l] = true;
        }
    };
    for (id, nc) in cmap.iter_nodes() {
        let d = *depth_of.get(&id).unwrap_or(&0);
        for c in &nc.leading {
            // A comment ahead of the `WHEN` / `OTHERWISE` that introduces a
            // branch statement sits at the branch's own level, not the
            // statement's.
            let end = c.span.end as usize;
            let before_branch_head = head_depth.get(&id).filter(|_| {
                let at = toks.partition_point(|t| (t.start as usize) < end);
                toks[at..]
                    .iter()
                    .find(|t| t.kind != Kind::Comment)
                    .is_some_and(|t| matches!(t.kind, Kind::When | Kind::Otherwise))
            });
            let depth = before_branch_head.copied().unwrap_or(d);
            set_comment(
                &mut indent,
                &mut anchor,
                &mut by_comment,
                c.span.start as usize,
                end,
                depth * size,
            );
        }
        for c in &nc.dangling {
            set_comment(
                &mut indent,
                &mut anchor,
                &mut by_comment,
                c.span.start as usize,
                c.span.end as usize,
                (d + 1) * size,
            );
        }
    }
    // A `TRIGGERS:` phrase keeps its alignment to its definition, as the phrase
    // of a `CREATE` statement does.
    for phrase in &program.trigger_phrases {
        let first = line_index(&line_starts, phrase.start as usize);
        let last = line_index(&line_starts, phrase.end.saturating_sub(1) as usize);
        // A protected first line does not move, so no line of the phrase moves.
        let (to, from) = match protected[first] {
            true => (0, 0),
            false => (indent[first], leadings[first]),
        };
        for l in first + 1..=last {
            indent[l] = (leadings[l] + to).saturating_sub(from);
            anchor[l] = Some(first);
        }
    }
    for c in cmap.file_trailing() {
        set_comment(
            &mut indent,
            &mut anchor,
            &mut by_comment,
            c.span.start as usize,
            c.span.end as usize,
            0,
        );
    }

    // Property accessors: the walk puts the body one level below the property,
    // but `GET():` / `SET(...):` is a continuation line that keeps the author's
    // alignment, also when a body statement starts on it. Move each body to one
    // level below the column of its head, put its `END` at that column, and
    // own-line comments just before the head at that column too. A head or
    // `END` that follows other code on its line (`END GET. SET(...):`) takes
    // the column of that line, so source order matters: the `END GET.` line is
    // placed before the `SET` reads its column.
    for a in &accessors {
        let col = if protected[a.head_line] {
            leadings[a.head_line]
        } else if a.head_leads {
            let pl = a.property_line;
            let moved = if protected[pl] {
                0
            } else {
                indent[pl] as isize - leadings[pl] as isize
            };
            let col = (leadings[a.head_line] as isize + moved).max(0) as usize;
            indent[a.head_line] = col;
            anchor[a.head_line] = (!protected[pl] && pl != a.head_line).then_some(pl);
            col
        } else {
            indent[a.head_line]
        };
        let shift = (col + size) as isize - (a.body_depth * size) as isize;
        if a.end_line > a.colon_line {
            // A line moves with the body only when its indent came from the
            // body's depth. A line of stray tokens that no body statement
            // covers is a continuation of the property: moving it again on
            // each pass would never settle. A continuation line of a statement
            // that starts on the head or colon line keeps its offset from that
            // line, which holds the head's column and not the body's depth.
            let moved = |indent: &[usize], l: usize| -> usize {
                if starter[l].is_none()
                    && !by_comment[l]
                    && let Some((d, fl)) = cover[l]
                    && d >= a.body_depth
                    && fl <= a.colon_line
                {
                    // `leadings[l] + indent[fl] - leadings[fl]`, kept at 0 or more.
                    return if protected[fl] {
                        leadings[l]
                    } else {
                        (leadings[l] + indent[fl]).saturating_sub(leadings[fl])
                    };
                }
                if by_comment[l] || cover[l].is_some_and(|(d, _)| d >= a.body_depth) {
                    return (indent[l] as isize + shift).max(0) as usize;
                }
                indent[l]
            };
            for l in a.colon_line + 1..a.end_line {
                indent[l] = moved(&indent, l);
            }
            indent[a.end_line] = if a.end_leads {
                col
            } else {
                moved(&indent, a.end_line)
            };
        }
        let first = program
            .comments
            .partition_point(|c| (c.span.end as usize) <= a.head);
        for c in program.comments[..first].iter().rev() {
            let end = c.span.end as usize;
            let at = toks.partition_point(|t| (t.start as usize) < end);
            let next_code = toks[at..].iter().find(|t| t.kind != Kind::Comment);
            if next_code.is_none_or(|t| t.start as usize != a.head) {
                break;
            }
            set_comment(
                &mut indent,
                &mut anchor,
                &mut by_comment,
                c.span.start as usize,
                end,
                col,
            );
        }
    }

    let content_starts: Vec<usize> = lines.iter().map(|l| l.content_start).collect();
    let mut content: Vec<String> = lines.into_iter().map(|l| l.content).collect();
    // A line ending inside a token is part of its value: `split_lines` took
    // every `\r` before the `\n` as the terminator, but the flush writes its
    // own ending after the content. Keep the `\r` bytes that ending does not
    // write again: all of them for `\n`, all but one for `\r\n`. Dropping one
    // for `\n` too would cost the token a `\r` on each pass.
    let drop_cr = ending.starts_with('\r');
    for l in (0..n).filter(|&l| ends_inside[l]) {
        let nl = line_starts[l + 1] - 1;
        let end = if drop_cr && nl > content_starts[l] && src_bytes[nl - 1] == b'\r' {
            nl - 1
        } else {
            nl
        };
        content[l] = source[content_starts[l]..end].to_string();
    }

    // `toks` is the caller's single tokenization of `source`, shared with the
    // semantic guard so the file is lexed once, not twice (the protected-line
    // scan above and the keyword transform both consume it). A single pass keeps
    // multi-line tokens (strings, includes, block comments) intact as one token
    // each.

    // In-place token edits, per line: the white space before punctuation, and
    // keyword recasing/abbreviation (U5). Both read the whole-source
    // tokenization, so a multi-line block comment stays a single comment token
    // and its interior is never mistaken for code.
    let mut edits: Vec<(usize, usize, usize, String)> = Vec::new();
    let mut edit = |start: usize, end: usize, new_text: String| {
        let li = line_index(&line_starts, start);
        let cs = content_starts[li];
        // Leading white space is the indent's, also before a `.` or `,` that
        // follows a line comment's line feed.
        if start < cs {
            return;
        }
        let len = end - start;
        // A change of width before a tab in a string changes the string.
        if new_text.len() != len && tab_at[li].is_some_and(|tab| start < tab) {
            return;
        }
        let col = start - cs;
        if col + len <= content[li].len() {
            edits.push((li, col, len, new_text));
        }
    };

    let mut colons = colons.unwrap_or_default();
    colons.sort_unstable();
    for gap in punctuation::joins(source, toks, &colons) {
        edit(gap.start, gap.end, String::new());
    }

    // Recasing is a no-op under a preserving style.
    if keywords::wants_transform(style) {
        let is_name = keywords::name_uses(source, toks, program);
        let var_heads = keywords::var_statements(source, toks);
        for (ti, t) in toks.iter().enumerate() {
            if t.kind == Kind::Eof {
                break;
            }
            if !keywords::is_transformable(t.kind) || is_name[ti] {
                continue;
            }
            let raw = t.slice(source);
            let new_text = keywords::transform_token(raw, t.kind, !var_heads[ti], style);
            if new_text != raw {
                edit(t.start as usize, t.end as usize, new_text);
            }
        }
    }

    // Applied right-to-left, to keep the offsets of a line valid.
    edits.sort_by_key(|&(line, col, ..)| (line, col));
    for (line, col, len, new_text) in edits.iter().rev() {
        content[*line].replace_range(*col..*col + *len, new_text);
    }

    // `end_with_type`: insert the type keyword after each typed block's bare
    // END. Runs after recasing so the END it follows already has its final case.
    if style.end_with_type {
        for (line, ty) in &typed_ends {
            if tab_at[*line].is_some() {
                continue;
            }
            if let Some(updated) = apply_end_type(&content[*line], ty, style) {
                content[*line] = updated;
            }
        }
    }

    for (l, text) in content.into_iter().enumerate() {
        if protected[l] {
            // Emit verbatim: prepend the original leading whitespace (the reindent
            // never applies to a line inside a multi-line token) and mark the line
            // protected so blank-normalization leaves it untouched.
            let leading = &source[line_starts[l]..content_starts[l]];
            buf.push_protected(format!("{leading}{text}"));
        } else if text.is_empty() {
            buf.push_blank();
        } else {
            buf.push(indent[l], text);
        }
    }

    for (l, slot) in anchor.iter_mut().enumerate() {
        if protected[l] {
            *slot = None;
        }
    }
    (buf, anchor, ending)
}
