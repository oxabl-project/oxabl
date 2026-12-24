# One lexed and parsed unit for each text

Issue #502 (part of #498). Status: design, and the first, the third and the
fifth slice are done ([Slices](#slices)).

This design makes each run of oxabl lex and parse each distinct text one time.
A run is one `oxabl check` (all its roots), one pass of `check --watch`, or one
revision of a buffer in the daemon. A **unit** is a text with its tokens, its
tree and, when a stage asks, its line table (`SourceMap`).

## The problem

Each stage lexes and parses the text that it gets. No stage can give its tokens
or its tree to the next stage. Lexing and parsing are 38% of the CPU of a
whole-workspace `oxabl check` on a real workspace (#498). Include text is 90%
of all lexed bytes, and the 10 most shared includes are 53%.

### What `oxabl check` lexes and parses today

The table gives the full-file calls of `tokenize` and `parse_program` for one
root, with the function that calls them. The numbers are callgrind counts of
the release binary at commit `89ab4c3`, with `-j 1`.

| Text | Lexed by | Parsed by | When |
| --- | --- | --- | --- |
| The root as written | `oxabl_index::may_be_expanded` | the same | The `SHARED` producer scan, for a root with a `{` (#501, #574) |
| The root as written | `oxabl_index::Written::parse` | the same | The producer scan, for a root that may say `NEW SHARED`; and the index, when another root `RUN`s the root or names its class |
| The root as written | `oxabl_formatter::format_source_inner` | the same | The format check |
| The format candidate | `oxabl_formatter::guard::preserves_with_input_tokens` | not parsed | The format check |
| The expanded root | `oxabl_analyze::collect_from_expanded_with_summaries` | the same | The analysis and the lint rules |
| The expanded root | `ResolveWalker::receiver_is_no_class` (`names_after_widget_keywords`) | not parsed | The resolve pass, for a bare receiver that does not resolve in a file with a `USING` |
| Each `RUN` target and class the root reaches | `Written::parse` (and the expanded text of the target, when its own text does not give its facts) | the same | `BatchIndex::facts_for`, one time for each **thread** that reaches the file |
| Each `RUN` target the root reaches with arguments (`strict.calls`) | `program_signatures_at` | the same | `BatchIndex::signatures_of`, only when the parse of `facts_for` did not give the parameter lists: they are not whole in the text as written, or the target is a class |

The table is the state before the first slice. Since the third slice, a root
that expands to itself is one text: the format check and the analysis read the
lex and the parse that the analysis made, and the two rows for the root as
written and the expanded root are one lex and one parse.

The floor is one lex and one parse of each distinct text: the expanded root,
the root as written (the formatter must see the raw text, KTD4), and each
indexed file. The format candidate is a new text, so it adds one lex when it is
not the root.

Measured before the first slice (instructions, callgrind, `-j 1` unless the row
says otherwise):

| Run | Instructions | `tokenize` full calls | `parse_program` full calls |
| --- | --- | --- | --- |
| `check resources/lsp_bench.p -I resources` | 94.9 M | 4 | 3 |
| `check big.p` (1 MB, generated) | 1,191.6 M | 5 | 3 |
| `check src`, generated `ci` workspace (300 roots) | 1,171.4 M | 1,407 | 1,107 |
| `check`, 220 roots of a real workspace, `-j 1` | 8,691 M | 1,109 | 889 |
| the same, `-j 4` | 9,010 M | 1,175 | 955 |

On the real roots, `-j 4` costs 3.7% more instructions than `-j 1`: each of
the four threads indexes the `RUN` targets and classes that its roots reach
(`Written::parse` goes from 240 to 306 calls). For one large real root,
`facts_for` is 26% to 44% of its instructions (#498).

### What the daemon lexes and parses today

For one revision of a buffer the daemon keeps the expansion (`expanded_text`)
and the diagnostics in salsa (`crates/oxabl_daemon/src/db.rs`), but no tokens
and no tree. Each feature lexes and parses again:

| Feature | Text | Lex and parse at |
| --- | --- | --- |
| Diagnostics | expanded | `oxabl_analyze::collect_from_expanded_with_summaries` |
| Navigation model (definition, highlights, semantic tokens, references in the file) | expanded | `oxabl_pipeline::navigate` (`navigation_model` query) |
| Effect summaries, effect lenses | expanded | `oxabl_pipeline::effects` |
| Inlay hints (database) | expanded | `oxabl_analyze::database_hints_from_expanded` |
| Outline, breadcrumbs | as written | `oxabl_pipeline::outline` |
| Folding, selection ranges | as written | `oxabl_pipeline::syntax` |
| Format Document | as written | `oxabl_formatter::format_source_inner` |

The diagnostics and the navigation model also run the semantic passes two
times on one expansion.

The table is the state before the fifth slice. Since then, each feature of the
table reads the unit of the revision ([The daemon](#the-daemon)).

## Rules

1. **One unit for each distinct text in a run.** A stage that needs the tokens
   or the tree of a text takes them from its unit. It does not lex or parse
   the text again.
2. **Two kinds of unit, two types.** `RawUnit` holds the text as written, lexed
   and parsed with preprocessing off: every span is a byte offset in the file.
   `ExpandedUnit` holds the expanded text and its `ExpandedFile` (the map back
   to the files). The formatter takes only a `RawUnit`. The analysis takes only
   an `ExpandedUnit`. A function cannot take one for the other.
3. **A unit lives as long as its root, not as long as the run.** Peak memory
   must not grow with the number of roots. Facts (the declarations that the
   index keeps) can live for the run. Trees and tokens cannot.
4. **The same output.** Findings, format output, exit codes and the order of
   the output do not change, at any thread count.
5. **Fail closed.** A unit that a stage cannot trust (another text, tokens that
   do not end at the end of the text) is not used: the stage lexes again. It
   does not guess.

## The design

### The unit

```text
RawUnit      { text: Arc<str>, tokens: Vec<Token>, program: Program, map: OnceLock<SourceMap> }
ExpandedUnit { expanded: Arc<ExpandedFile>, tokens: Vec<Token>, program: Program, map: OnceLock<SourceMap> }
```

The unit is made by one function for each kind (`RawUnit::parse(text)`,
`ExpandedUnit::parse(expanded)`) in `oxabl_pipeline` (`src/unit.rs`). Each is
`Send + Sync + 'static`, and a static assertion fails the build when a field
stops being so. The crates below the pipeline keep functions that take tokens
and a tree (`oxabl_formatter::format_with_tokens` exists, #579;
`oxabl_analyze::collect_from_parsed` is the sibling of
`collect_from_expanded_with_summaries` that takes the tokens and the program).
They do not know the unit type.

A `RawUnit` keeps the comment table of its parse, because the formatter needs
it. The analysis does not read comments, and the statements and pools of a
parse with the table are equal to those of a parse without it
(`without_comments_skips_comment_table_but_keeps_identical_statements`), so the
analysis can read a `RawUnit`.

The daemon's inspection type for a debug request (the editor command that
shows the expanded compilation unit) is `oxabl_daemon::db::ExpansionInspection`,
made by `compute_expansion_inspection`. Before slice 5 it was also called
`ExpandedUnit`; slice 5 renamed it, so `ExpandedUnit` names only the pipeline
type and the daemon's `expanded_unit` query reads it.

`RawUnit::parse` and `ExpandedUnit::parse` never stop. A request that an edit
may cancel makes its unit with `RawUnit::parse_between` or
`ExpandedUnit::parse_between`. They call a checkpoint after the lex, before each
top-level statement and after the parse, as `collect_from_expanded_with_summaries`
does with `WorkspaceIndex::checkpoint`. The daemon must use them (slice 5):
`an_analysis_checks_for_a_pending_write_at_each_statement_of_each_walk`
(`crates/oxabl_daemon/src/db.rs`) fails when a parse or a walk does not check.

`LazyRawUnit` holds the text of a root and the `RawUnit` that a stage may make
for it. See the next section for why the unit is not made up front.

### Who owns it: the command line

`CheckPass::root` (`crates/oxabl/src/main.rs`) reads the source and owns the
root's units on its worker thread. It holds a `LazyRawUnit` and gives it to the
analysis (`LintPipeline::run_with_unit`) and, after it, to the format check
(`FormatPipeline::format_unit`). The unit is dropped when the root is done,
before the worker takes the next root. No unit goes into a map that the run
keeps.

When the expansion did not change the text (no include, no directive, no
reference), the expanded text is the raw text. Then the analysis makes the
`RawUnit` and reads its tokens and its tree, and the format check finds the unit
made. The expansion says this at no cost: `ExpandedFile::is_identity` is set
where `expand_source_recording` copies the text. It is true when preprocessing
is off, and when the expansion is one chunk that is the whole root. The analysis
also checks that the text of the unit is the expanded text byte for byte
(`RawUnit::serves`, rule 5), and falls back to its own lex and parse when it is
not, or when the unit could not be made.

The unit is made by the analysis, on demand, and not up front, for two reasons.
A root with an include or a directive does not need the raw tokens until the
format check. A unit made before the analysis would keep two token vectors and
two trees alive during the analysis of such a root (rule 3). It would also copy
the text of every root into the unit, which a root that expands to itself repays
and any other root does not: on `lsp_bench.p` the copy alone was +0.6% of the
instructions. So a root that expands to itself is lexed and parsed once, by the
analysis, and any other root costs what it cost before: one lex and parse of the
expansion, then one raw lex and parse for the format check. With the analysis
off, the format check formats the text alone, once. The lexer or the parser can
panic: `LazyRawUnit` keeps the contained panic. The analysis fails the run with
it, and the format check reports it as an internal panic
(`FormatPipeline::format_lazy`). Neither stage lexes the text again, because it
would panic the same way. `check` then reports two failures and exits 1, and the
default hook prints one panic message for the root. The test site
`OXABL-TEST-PANIC:unit` in `RawUnit::parse_between` reaches this path.

The raw unit parses with the comment table, and the analysis alone parsed
without it. A panic that only the comment table causes now fails the analysis as
well as the format check. This can only add failures, never remove one: every
panic of the parse without comments also happens with them. It is accepted to
avoid a second run.

When the shared unit panics, the identity root still counts as known with no
includes in the includers map. This is a true fact from a successful expansion.
An analysis panic differs: it leaves the root unknown.

The `ExpandedUnit` for a root with includes is not used by `check` yet. The
analysis of such a root still lexes and parses its expansion inside
`collect_from_expanded_with_summaries`, one time. Nothing else in the run reads
the expansion's tokens, so the unit has no second reader here. The daemon has
several (slice 5).

### The index: `facts_for`

The index keeps facts, not units. Facts are small (names, signatures, members),
and the run reads them many times.

- **One index of facts for the run** (first slice). A walk on several threads
  gives each thread a `BatchIndex` of its own, because one index for all
  threads makes them wait on its lock (2.4 times slower at 24 threads). Each
  thread indexed every file that its roots reach. `oxabl_index::SharedFacts`
  is one map, for the run, from a normalized path to a slot: the id of the file
  and its facts in a `OnceLock`. Each thread's index still keeps its own memo
  and answers, so its answers do not change. On a miss it takes the slot of the
  run: the first index that reaches the file indexes it, and an index that
  reaches it meanwhile waits for that one. The index of a file does not call
  the index again, so a wait cannot be a deadlock. The ids come from the slot,
  so one file has one id in every thread. The ids never reach the output (the
  output of `-j 1` and `-j 16` is the same, and their ids are different). A
  second index of the run must not mint ids of its own, so
  `BatchIndex::with_shared_facts` refuses an index that has done a lookup.
- **The parameter lists of a target** (`strict.calls`) live in the same slot.
  When the parse that gives the facts of a program shows the lists of its main
  block and of all its internal procedures whole, and the facts need no
  expansion, the slot keeps them, and no stage reads or parses the target
  again. When they are not whole there (an `{include}` or an `&IF` may hold a
  parameter), or the facts come from the expanded text, the slot keeps what the
  text as written shows. The first index that asks then reads the target again
  and expands it if a list is not whole, but does not parse the text as written
  again. So the written text of a target is parsed once for the run.
- **The expanded text of a target** is parsed once for the run too, when the
  `TX004` pass runs. That pass parses each `RUN` target as expanded, before the
  first root is linted, and offers the lists of that parse to the run
  (`BatchIndex::offer_expanded_signatures`). The index expands the target and
  takes the offered lists only for a text with the same hash (blake3). An
  offered answer depends on that text and on nothing else: the tokens, the tree
  and `ProgramSignatures::of` are functions of the text. A target whose two
  expansions differ (another search path, `--no-preprocess`) is parsed by the
  index. Without the pass, the index parses the expanded text itself, once.
  This removed 4.7 G of 112.07 G instructions from a strict check of the
  generated `medium` workspace (616 targets, 74 MB of expanded text).
  An index with no `SharedFacts` (the daemon's feature queries) keeps none of
  this and reads and parses the target when it asks. A run without
  `strict.calls` keeps the lists in the slots until its end; this is left work,
  and the cost is small (one walk of the top-level statements of each file).
- **Key.** The run assumes that no file changes while it runs, as the memo of
  each index does. So the key is the path. The daemon keys by file and disk
  revision (salsa inputs), which is the content stamp.
- **The facts of a root.** A root that another root `RUN`s or names as a class
  is indexed from its text as written. Its `RawUnit` is the same parse. When
  the worker that checks the root makes its `RawUnit` and the run's slot for
  the root is empty, the worker can fill the slot from the unit (the declare
  pass of `Written::facts`). This saves the lex and the parse of the index,
  but adds the declare pass to roots that no other root reaches. Measure the
  share of roots that the index reaches before this slice.
- **Files that are not roots** (classes and targets in an include path that
  the walk does not cover) keep their own parse in the index. It is one parse
  for the run now.

### A token cache for shared include text

Include text is 90% of the lexed bytes on a real workspace, and the 10 most shared includes are 53%. `ExpandedFile::tokenize` copies the tokens of an include that another expansion lexed (`oxabl_lexer::TokenCache`, #914). The lexer runs on the expanded text, not on each file, and a token can start in one include and end after it (a `{&name}` in the middle of a word, an include that ends without a line end). So the tokens of the cache are always those of `tokenize` over the whole text, by these rules:

- A region is the text of one include expansion, a nested one too. It is found by its bytes, with a hash and a full compare, never by its path: an argument or a macro changes the text.
- A run is the tokens of the region lexed alone, up to its last line that is not blank. No token or gap of the run reads past the region. The last line is lexed where it stands.
- A run is copied only when the lexer has just read the first token of the run at the start of the region, and its state (a `&DEFINE` value open, an `&IF` condition open) is that of the run after its first token. The lexer goes on after the run with the state of its end.
- A debug build compares every result with a full lex. The `lex` fuzz target and `crates/oxabl_lexer/src/regions_tests.rs` cover the edges.

The cache is one for the process, behind a read-write lock. It does not look up a region under 2 KiB, keeps a text from its second sight, so a text with arguments of its own does not hide the includes inside it, and holds at most 8 MiB of text and tokens. One run takes at most a quarter of that, and a run that was used is passed over once before it is dropped.

The analysis, `ExpandedUnit`, the effect summaries and the database hints use it. Navigation, references and completion lex the expanded text themselves. The token vector is still made for each root (#503: the token vector is 18% to 27% of the peak heap); the cache saves the lex of the text. `docs/performance.md` has the numbers.

### A statement cache for shared include text

The parse of include text that another root expanded to before is copied too (`oxabl_parser::StatementCache`, `crates/oxabl_parser/src/parser/shared.rs`, #914). `ExpandedFile::parser` gives the include regions to the parser. The program of a parse that copies is that of a parse of every statement: the same pools, names, node ids and spans.

A **run** is a chain of sibling statements, in the body of a block or at the top of the program, from the first statement that starts in a region. The last statement of the chain is parsed, not copied, so a copied statement read no further than text that is the same. A run is copied only when all of these hold:

- The bytes of the region are those of the run, by a hash and a full compare.
- A statement starts at the place of the region where the run starts, and the tokens up to the statement after the run have the same kinds.
- The parser state that lasts longer than one statement is that of the run: whether the text is in an `INTERFACE`, the short names that `USING` imported, and each answer to "does a method of this file have this keyword for its name" that the parse of the run asked for.
- The run does not go past the nesting limit at this place.

A run ends before an `END`, a `WHEN` or an `OTHERWISE`, which the loop around it must see. It is not kept when its parse records an error, leaves a block to the end of the text, adds a short name of `USING` or a trigger phrase, or reaches a limit. It is not kept either when a handle or a name of its nodes points outside what it cut.

A copy (`oxabl_ast::PoolRun`) appends the range of each pool that the run stored and adds one offset to each kind of handle, to the node ids and to the spans. Names are interned again in the order the parse first asked for them. The trait that moves the nodes lists each field with no `..`, so a new field of a node does not compile until it is listed.

The cache is one for the process. The WebAssembly build does not use it. It does not look up a region under 2 KiB, keeps a run from the second sight of its text, and holds at most 3 MiB of text and nodes, with the rules of the token cache for what to drop. A debug build compares every parse that copied a run with a full parse. `crates/oxabl_parser/src/parser/shared/tests.rs` has a test for each condition, `check_lex_parse_counts.rs` counts the parsed bytes, and the `preprocess_parse` fuzz target parses each input under other text with one cache.

The declare and resolve passes still walk every statement of a root. `docs/performance.md` has the numbers.

### The daemon

The workspace pass of the daemon (`oxabl_daemon::pass`, the workspace
snapshot) analyses its files with `ReverseGraph::analyse_parts`, one
`LintPipeline` for each thread. Each pipeline shares one `SharedFacts` for the
pass, as `check` does (the first slice): a file that many analyses reach is
indexed once for the pass and not once for each thread. The pass makes the
`SharedFacts` and drops it at its end, so the key is the path, as in `check`:
the pass reads each shared include once ([One read of each file](#one-read-of-each-file)), and `Stamping` keeps the stamp of the first read of each file.
Each analysis still lists the files it took its facts from, because the facts
carry the observations of the read that made them
(`docs/design/workspace-pass.md`, "The facts of the pass"). The facts of the
open buffers in salsa (the file and revision key) are another cache and
unchanged.

The daemon is the only crate that knows salsa. Two tracked queries
(`crates/oxabl_daemon/src/db.rs`):

```text
#[salsa::tracked(returns(clone), no_eq, lru = 16)]
fn expanded_unit(db, buffer) -> Option<Arc<ExpandedUnit>>  // reads expanded_text
#[salsa::tracked(returns(clone), no_eq, lru = 16)]
fn raw_unit(db, buffer) -> Option<Arc<RawUnit>>            // reads buffer.text
```

- Salsa keeps a value that is `Send` and `Sync`. A static assertion in
  `unit.rs` fails the build when a field of a unit stops being so.
- Each query makes its unit with `parse_between` and the checkpoint
  `unwind_if_revision_cancelled`, so an edit stops a long parse at the next
  statement (the checks that `crates/oxabl_daemon/src/db.rs` counts). A lex or a parse that
  panics gives `None`; the reader then runs on the text alone, and its own
  guard reports the panic as before. `catch_panic` lets salsa's `Cancelled`
  unwind pass, because its payload is not a message.
- `no_eq`: a unit is never compared. The queries that read it (diagnostics)
  are compared and back-date as before.
- **The identity.** When the expansion is the identity, `expanded_unit` makes a
  `RawUnit` of the expanded text, with its comment table, and gives it through
  `ExpandedUnit::of_raw`. `raw_unit` then gives that raw unit when its text is
  the buffer's text. So a buffer that expands to itself is lexed and parsed
  once. The dependency goes from `raw_unit` to `expanded_unit`, not the other
  way: `expanded_unit` reads only `expanded_text`, so an edit that leaves the
  expansion equal (a byte-identical edit) runs neither it nor the diagnostics
  (`byte_identical_edit_skips_the_collect_phase`). For any other buffer,
  `raw_unit` reads `expanded_text` to see that it is not the identity, and
  lexes and parses the text alone; it does not make the expanded unit.
- The same `lru` as `expanded_text`, so the daemon keeps a unit for the 16 most
  recent buffers (`set_buffer_capacity`).
- **Readers of `expanded_unit`:** the diagnostics (`LintPipeline::collect_unit`),
  the navigation model (`navigation_model_of`) and each navigation over it
  (`navigation_with_unit`: semantic tokens, document links, highlights, and the
  parameter-name hints of a file read alone, `compute_buffer_parameter_hints`),
  the effect summaries of the buffer (`build_effect_summaries_of`, also for the
  effect lenses), and the database inlay hints of a file read alone. The
  inlay hint worker holds no snapshot while it analyses, so it reads the unit
  on a short snapshot (`buffer_unit`) and analyses it after the snapshot is
  dropped (`HintSource::hints_over`, `database_hints_of`).
- **Readers of `raw_unit`:** the outline (and the reference lenses that read
  it), the folding and selection ranges, and Format Document. The language
  server computes them on its main loop with its own cache for each document
  version; it reads the unit through `buffer_raw_unit` on a snapshot of its own,
  and uses it only when the buffer holds the same text (`RawUnits` in
  `crates/oxabl_lsp/src/lib.rs`). The pipeline entry points are `outline_of`,
  `document_syntax_of` and `FormatPipeline::format_unit`.
- Completion keeps its own bases (`oxabl_daemon::completion`). A client that
  declares `textDocument.completion` makes one at each open, in the background
  (`docs/design/completion.md`, "The first base"). That is one more parse and
  two more lexes of the buffer, and one more navigation model (25 to 60 ms for
  10,000 lines in a release build). `lex_parse_counts_lsp.rs` counts them
  (2 parses and 3 lexes for a client that completes, with the text of the
  buffer). Bounds: a text over 1 MiB gets no base, and a base that no request
  has read stays for the newest 4 documents only, about 160 MB at most.
- **Not shared, and why.** The diagnostics run the typed semantic pass with no
  navigation sites, and the navigation model runs the untyped pass with its
  sites; the database hints build the scopes of the strict rules. They are three
  different analyses of one tree, and one pass for all of them is a change of
  `oxabl_semantic`. Go to definition, hover and signature help analyse the root
  anew on each request (`with_navigation`), because they read the open buffers
  of its includes (dropping the AST right after semantic analysis keeps
  `navigation/definitions` peak heap low). A file
  read in a selected include context analyses its root, not its own buffer, and
  reads no unit.

### Memory

- The command line keeps a root's units only while the worker checks the root.
  This does not add to the peak: the units replace texts and trees that each
  stage made and dropped.
- `SharedFacts` keeps one copy of the facts of each indexed file. Before, each
  thread kept its own copy. On a real workspace (16 threads) the peak RSS of
  `oxabl check` went from 886–932 MB to 701–719 MB.
- The daemon keeps at most 16 units of each kind, as `expanded_text`. An
  `ExpandedUnit` holds a copy of the `ExpandedFile` of its `Expansion`, so the
  expanded text of a buffer is kept twice; the tokens and the tree are the
  larger part of a unit.

### The guard

A test build counts what it lexes and parses: `oxabl_lexer`'s `test-counters`
feature counts the bytes that each lexer is given, and `oxabl_parser`'s
`test-counters` feature counts the calls of `parse_program` and the bytes that
their tokens cover. With `OXABL_TEST_LEX_PARSE` set, the `oxabl` binary prints
the counts. `crates/oxabl/tests/cli_tests/check_lex_parse_counts.rs` runs `oxabl check`
and fails when:

- a root that expands to itself and is formatted is lexed more than once
  (with the short texts that some passes lex alone, 1.5 times its size) or
  parsed more than once;
- the format candidate of such a root with drift is not lexed, or the root is
  parsed more than once;
- a root with an include is lexed or parsed more than once as expanded and once
  as written (the raw text of the root is short in the fixture, and the test
  checks that the include was expanded);
- the text of an include that ten roots read is lexed more than two times
  (in place for the first root, and alone for the cache), or, at `-j 4`, more
  than one time and once for each thread;
- a `RUN` target that many roots reach is parsed more than one time for the
  run, at `-j 1` and at `-j 4`, with the default rules and with
  `strict.calls` and arguments on the `RUN` statements.

`crates/oxabl_pipeline/tests/raw_unit.rs` tests the unit itself: that the stages
of an identity root together lex it once, that their answers equal those of the
separate stages, that a root with an include does not make its raw unit for the
analysis, that a unit serves only its own text, and that the format through a
unit equals the format of the text.

`crates/oxabl/tests/lsp_tests/lex_parse_counts_lsp.rs` guards the daemon. A test build
answers the request `oxabl/testLexParseCounts` with the counts of the daemon's
process. The test opens a buffer and asks, one and three times, for the
outline, folding and selection ranges, semantic tokens (full and range),
document links, highlights, inlay hints and Format Document, and fails when the
buffer is lexed or parsed more than once (a buffer that expands to itself), or
more than once as written and once expanded (a buffer with an include).

The guard does not cover `check --watch`: a pass of the watch ends on a
signal and prints no counts. `with_shared_facts` on the handles of
`crates/oxabl/src/watch.rs` has no test of its own.

Each slice makes the bounds smaller.

## Slices

1. **Done.** `check` and each pass of `check --watch` share the facts of the
   indexed files across threads (`SharedFacts`). The format check does not lex
   a candidate that is the source. The resolve pass reads the tokens of its
   context, and does not lex the expanded text again. The counters and the
   guard. Each change can merge alone, and the three are one pull request.
   The workspace pass of the daemon shares the facts of its files across its
   threads in the same way (#607).
2. **The producer scan.** #581 (a token scan for `may_be_expanded`) and #582
   (one expansion, no barrier). After these, no stage parses a root for the
   scan.
3. **Done, for the unit of a root that expands to itself.** `CheckPass::root`
   holds a `LazyRawUnit`. The analysis makes the `RawUnit` when the expansion
   did not change the text and reads its tokens and tree; the format check
   (`format_with_tokens`) reads the unit when it is there. The `ExpandedUnit` of
   a root with includes has no second reader in `check`, so `check` does not
   make it. Slice 5 uses it. TX004 does its work for a root twice (see
   [The TX004 pass](#the-tx004-pass)); that part of #251 is not done.
4. **The facts of a root from its raw unit**, if the measure in
   [The index](#the-index-facts_for) says it pays.
5. **Done.** The daemon units (`expanded_unit`, `raw_unit`). One lex and one
   parse of the buffer for each revision, for any number of feature requests
   (one more, of the text as written, when the expansion is not the identity).
   The bench is `daemon_cycle/features_on_one_revision`; see
   [Measurements of the fifth slice](#measurements-of-the-fifth-slice).
6. **A token cache for include text**, only if the measure says it pays.

## The TX004 pass

#251 asks for the work of TX004 to be done once for each root. It is not, and
the reason is the design, not a missing call. TX004 needs the transitive effects
of each callee, so a first pass (`build_workspace_effect_summaries_parallel`,
`oxabl_pipeline::effects::direct`) expands, lexes and parses every root,
and builds its flow graphs, scopes and database effects, before the first root
is linted. The lint run of the root then lexes and parses its text again and
builds its flow graphs and scopes again for the rules that read them (TX001 to
TX003 and TX005 read the scopes, and TX004 reads them to find the transaction
around a `RUN`). The two passes have the same text and different results, and
one of them is not over when the other starts.

Callgrind, release binary, `-j 1 --no-format`, the generated `ci` workspace
(300 roots, no `RUN` in a transaction), instructions:

| Rules | Instructions |
| --- | --- |
| the default rules | 575 M |
| `strict.transactions` without TX004 | 955 M |
| TX004 alone | 1,674 M |
| `strict.transactions` | 1,774 M |

TX004 alone adds 1,099 M. The first pass is 881 M of the 1,674 M (its
`direct` calls are 695 M, of which the effects and their scopes are 424 M), the
lint run of the roots is 782 M, and the scopes that TX004's rule builds in the
lint run are 289 M. Doing the flow graphs and scopes once would save about the
289 M, which is 17% of the run. It would also save the lex, parse and expansion
of the first pass, about the same again. To do it, one of these must hold:

- **Keep the products.** The first pass keeps each root's tokens, tree, flow
  graphs and scopes until the lint run of the root reads them. Their size is
  the size of the workspace's analysis (rule 3 forbids it: the peak must not
  grow with the number of roots), and the lint run of a root can start only
  after the first pass ends for all roots.
- **Order the work.** Lint a root when the summaries of its callees are done
  (the strongly connected components of the call graph, as `oxabl build`
  schedules compile jobs), and compute the direct effects of a root and its lint
  run in one visit of its worker. A root's units then live from its direct
  effects to its lint run, and not longer. Callers that wait for a callee hold
  their products, and a cycle must be cut. This is a design of its own, with its
  own memory rules and its own tests of the order of the output.
- **Make the first pass smaller.** The effects need the scopes and the scopes need
  the flow graphs, so there is no cheaper first pass than the one that exists.
  A pass that kept only what the summaries read (a root's call sites and
  their transaction blocks, a few spans) would let TX004 read them and need no
  scopes in the lint run, but TX001 to TX003 and TX005 still need the scopes.

None of these is a part of the raw unit. #251 stays open with this as its
design.

Three ways to stop the double work were measured on a generated workspace of 1,040 files with all `strict` rules, `check -j 1`. The pass costs 25.6 G of 107.7 G instructions in callgrind. A run with TX004 off takes 87.7 G against 102.9 G (`perf stat`), and that difference is smaller than the pass because the lint reuses its calls and parameter lists. The heap peak (DHAT) of the run is 84.9 MB.

| Design | Upper bound of the gain | Heap peak |
| --- | --- | --- |
| Keep the result of the pass for a file whose lint reads no field facts | none under `strict`: ST001 and two security rules read them in every file | not measured, nothing to keep |
| Compute the field facts in the pass and keep the effects for the lint | 3.2 G, the table-level effects of the pass | 135.2 MB (+59%) |
| Lint and summarise a file in one step | about 17 G: the expansion, tokens, tree, flow graphs, scopes and effects of the pass | 114.0 MB (+34%) with whole table-level effects kept, 88.7 MB (+4.5%) with summary nodes kept |

Only the third is worth building, and only with summary nodes. The heap figures of the third design were measured with the results of the pass still held, which that design no longer has. A run with no pass before the lint peaks at 63.1 MB and takes 87.75 G instructions, so the third design stays below the peak of today, and its gain is at most 14.7%. It is not built. A finding of TX004 is then known before the summary of its callee, so the report of a file with such a finding must wait for the summaries, and the pass no longer gives CL003 the parameter lists before the lint. The measured workspace has no `RUN` that TX004 reports, so it cannot show the cost of a design that lints such a file a second time.

One product is kept: the calls of each file (`FileCalls`). The first pass of a lint run extracts them for the files whose effects it computes and for the files that have a `RUN`, and the lint of the file takes them from the summaries (`CalleeSummaries::take_file_calls`) instead of walking the file again. The summaries keep a list only for a file that the run lints: no one takes the list of a file that is read because another one runs it. A kept list is the same as a new one because `FileCalls::extract` reads only the expanded text, its tokens and its tree. The tokens are a function of the text, and the tree is a function of the tokens and the text (the pass parses without the comment table, which changes no statement). The lint gets the summaries of a file only when the fingerprint of its expansion (the text is part of it) is the one the pass read, so an edited file extracts its calls again. No rule setting, schema or thread count is an input. The bytes kept are bounded by the lists of the files that the run has not linted yet: the lint of a file takes its list and frees it with the rest of the file's analysis. A list has at most `MAX_SITES` calls and blockers.

The other products of the first pass are not kept. The lint needs effects with field facts where the pass computes them without (`Detail::Tables`), and a kept tree, flow graphs or scopes would grow the peak by the size of the analysis of the workspace.

## One read of each file

Issue #914 (section 2 of #912). A run reads and decodes each shared include one time, and asks one time whether a path exists. A run is one `oxabl check`, one pass of `check --watch`, `oxabl effects` or `db check`, one workspace pass of the daemon, or one `oxabl build` refresh. Before, each analysis read its includes again: on a generated workspace of 14,380 files, one `check` opened 287,000 files and made 870,000 `statx` calls.

### Where it lives

`oxabl_workspace::CachedFileSystem` wraps the `FileSystem` of a run. It is not a part of `SharedFacts`: every stage that reads through the `FileSystem` trait gets it with no change, and it works for runs that have no facts. Each run makes its own and drops it.

| Run | Layers, outermost first |
| --- | --- |
| `check`, each pass of `check --watch`, `effects`, `db check` | `CachedFileSystem`, `EncodedFileSystem` |
| Daemon workspace pass | `ObservingFileSystem`, `CachedFileSystem`, `Stamping`, the files of the session |
| `oxabl build` refresh | `ObservingFileSystem`, `CachedFileSystem`, `SnapshotFs` |

The observer is above the cache, so each analysis records each path that it asked for, also when the answer is a kept one. `Stamping` and `SnapshotFs` are below it: the stamp or the hash is of the one read that all analyses share.

`format --check` and `analyze` of one file read each file one time already, so they have no cache.

### What it keeps

- **Include texts**, from the first read: at most 64 KiB for one file and 2 MiB for all files. The includes that make nearly all the reads of a run are a few hundred small files, asked for early.
- **Nothing of a program** (`.p`, `.w`, `.cls`): neither its text nor whether it exists. A run reads a program for its own analysis and not often again, the programs of a tree are far larger than the bound, and a path for each of them costs memory.
- **Name resolutions and existence answers** of the other paths.
- **Failed reads** that the file itself gives (missing, a directory, bytes that do not decode). The error is rebuilt with the same kind and message. Other errors are not kept.

The key is the exact spelling of the path. Two spellings of one file are two reads, which is correct. `x.i/` and `x.i` are equal as `Path` values and do not read the same.

Threads that ask for one file at the same time wait for one read of that file. No lock of the map is held over a read. A hit takes a read lock of one shard and clones no path.

### Changes during a run

A run that reads an include one time sees one text of it, also when a person saves the file during the run.

- `check --watch` and the daemon make a new cache for each pass.
- `check --fix` never writes an include (`docs/design/quick-fixes.md`), and its second run makes a new cache.
- `oxabl build` checks after the analyses that each file is still as they saw it. Before it analyses again, it drops all kept answers (`CachedFileSystem::clear`). Without this, a kept text of a file that is gone would make each round see the same change, and the refresh would fail.

### The guard

With `OXABL_TEST_FS_TALLY` set, a test build counts the reads (`fs.read`) and the existence checks (`fs.exists`) of each path. `crates/oxabl/tests/cli_tests/read_counts.rs` fails when `check` (at 1 and 8 jobs), `effects` or `build --plan` reads an include of many programs more than one time. `crates/oxabl/tests/lsp_tests/read_counts_lsp.rs` does the same for a workspace pass of the daemon. `build_plan_race.rs` removes an include while a refresh is held after its analysis (`OXABL-TEST-HOLD:build.analysed`).

### Measurements

A generated `erp` workspace (14,380 files), release build, 24 cores. System calls of one `check --json`:

| Call | Before | After |
| --- | ---: | ---: |
| `openat` | 287,221 | 45,509 |
| `read` | 573,658 | 90,247 |
| `statx` | 870,175 | 70,836 |

Median of three runs, on a loaded machine:

| `check --json` | Wall | User CPU | System CPU | Peak RSS |
| --- | --- | --- | --- | --- |
| `-j 1` | 29.7 s to 25.0 s | 27.9 s to 24.4 s | 1.68 s to 0.48 s | 150.5 MB to 154.2 MB (+2.5%) |
| `-j 8` | 4.11 s to 3.88 s | 30.6 s to 30.3 s | 1.95 s to 0.69 s | 270.6 MB to 273.3 MB (+1.0%) |
| `-j 24` | 1.95 s to 1.63 s | 32.1 s to 31.8 s | 2.33 s to 0.91 s | 604.9 MB to 613.7 MB (+1.5%) |

2 MiB is the bound because of the peak memory on one thread: with 4 MiB it rose about 5%, and saved few further reads (`openat` 40,284).

The other runs on the same workspace: `effects --index-report` goes from 287,025 to 48,624 `openat` calls. A cold `build --plan` goes from 279,729 to 43,720, and its system CPU from about 2.5 s to 1.0 s. A cold workspace pass of the daemon keeps its wall time and peak memory, and its system CPU goes from 2.4–3.6 s to 0.9–1.5 s.

The output of `check --json`, `analyze`, `effects` and `format --check` is the same, byte for byte, with the same exit code, at 1, 8 and 24 jobs, also with the `strict` groups on.

### Not done: a table of the scan places of an include

The preprocessor scans the text of an include again for each expansion of it (`scan.rs`). A table of the braces, `&`, quotes and comments of each text could be made one time. On 100 programs of the `erp` workspace, all of the preprocessor is about 3% of the instructions and its scanning about 1.7%, so a table cannot gain the 2% that would make it worth its code.

## Measurements of the first slice

Callgrind, release binary, instructions. Base `89ab4c3`.

| Run | Base | Slice 1 | Change |
| --- | --- | --- | --- |
| `check resources/lsp_bench.p -I resources` | 94.9 M | 80.2 M | −15.5% |
| `check big.p` | 1,191.6 M | 1,130.3 M | −5.1% |
| `check -j 1 src`, generated `ci` (300 roots) | 1,171.4 M | 1,077.9 M | −8.0% |
| `check -j 1`, 220 real roots | 8,691 M | 8,617 M | −0.9% |
| `check -j 4`, the same 220 real roots | 9,010 M | 8,657 M | −3.9% |
| `check -j 1`, four large real roots | 2,210 / 619 / 479 / 395 M | 2,123 / 599 / 476 / 396 M | −3.9% / −3.3% / −0.6% / +0.1% |

Whole real workspace (about 10,400 roots, 16 threads, a loaded machine, two
runs each): 183–186 CPU-s and 886–932 MB peak RSS before; 168–171 CPU-s and
701–719 MB after.

The output of `check` (text and `--json`) and of `format --check` is the same,
byte for byte, with the same exit code, on: `resources`, `crates`,
`crates/oxabl/tests/fixtures`, `lsp_bench.p`, `big.p`, the generated `ci`
(also with `--include-findings 100`) and `medium` workspaces, at `-j 1` and
`-j 4`, and the real workspace at the default `-j`, at `-j 3` and with `--json`.

## Measurements of the third slice

Callgrind, release binary, instructions, `-j 1` for the walk. Base `edee92a0`.
`check-big` is `big.p` of `scripts/bench/cli.sh` (1 MB, a root that expands to
itself); `check-lsp` is `resources/lsp_bench.p` with its includes, so it does not
expand to itself; the 300 roots of the `ci` workspace have includes for the most
part (30 of them expand to themselves).

| Run | Base | Slice 3 | Change |
| --- | --- | --- | --- |
| `check big.p` | 586.5 M | 484.9 M | −17.3% |
| `check -j 1 src`, generated `ci` (300 roots) | 722.8 M | 714.6 M | −1.1% |
| `check resources/lsp_bench.p -I resources` | 44.22 M | 44.18 M | −0.1% |
| `format --check -j 1 src`, generated `ci` | 142.77 M | 142.77 M | 0 |

`big.p` goes from 3 full lexes to 2 (the root once for both stages, and the
format candidate, because `big.p` has drift). The 300 roots go from 837 to 807
full lexes. A root that does not expand to itself is lexed and parsed exactly as
it was. The change in `check-lsp` is below the noise of the hash maps.

The output of `check` (text and `--json`, with and without `--no-preprocess`)
is the same, byte for byte, with the same exit code, on: `resources`, `crates`,
`crates/oxabl/tests/fixtures`, `lsp_bench.p`, the generated `ci` workspace, and
the same workspace with `strict.transactions`, `strict.database`,
`strict.calls` and `strict.handles` on (1,828 lines of findings), at `-j 1` and
`-j 4`.

## Measurements of the fifth slice

Criterion and counting-allocator numbers, release build, base `2c64985f` (PR #648) vs slice 5:

| Benchmark | Base | Slice 5 | Change |
| --- | ---: | ---: | ---: |
| `daemon_cycle/features_on_one_revision` (time) | 12.85 ms | 10.26 ms | −20.1% |
| `daemon_cycle/features_on_one_revision` (allocations) | 19,801 | 17,093 | −13.7% |
| `daemon_cycle/features_on_one_revision` (bytes requested) | 20.72 MB | 16.02 MB | −22.7% |
| `daemon_cycle/features_on_one_revision` (peak heap) | 4.29 MB | 1.47 MB | −65.7% |
| `signature/parameter_hints` (time) | 16.46 ms | 10.78 ms | −34.5% |

`lex_parse_counts_lsp` verifies through `oxabl lsp` that a buffer expanding to itself is lexed and parsed once across diagnostics, outline (`includes = true` and `false`), folding, selection ranges, full and range semantic tokens, document links, document highlights, parameter and database inlay hints, effect code lenses, and Format Document (1 and 3 rounds), and that a buffer with an include is lexed and parsed once as written, once expanded, and once for the include outline.
