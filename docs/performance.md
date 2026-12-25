# Performance guide

This guide tells you how to measure oxabl: the benches, the generated
workspace, the memory numbers, the command line script and CodSpeed. Measure
before and after a change, on the same input, and put both numbers in the pull
request.

## The benches

All benches use Criterion through `codspeed-criterion-compat`. CodSpeed runs
every `[[bench]]` target of the workspace on each push and pull request
(`.github/workflows/codspeed.yml`).

The end-to-end benches are in `crates/oxabl_bench` (not published) and in
`crates/oxabl_daemon/benches/daemon_features_bench.rs`. They read every file
from an in-memory file system, so the Simulation instrument counts all of
their work. `workspace_symbols/query` is the only exception: its workspace pass
reads the disk, but outside the measured part.

| Bench | Input | Surface |
| --- | --- | --- |
| `check/file` | `resources/lsp_bench.p` and its two includes | `oxabl check <file>`: the lint run, then the format check, on a new pipeline |
| `check/identity_root` | the parser fixtures that expand to themselves and format, four times (about 100 KB, no include, no directive) | `oxabl check <file>` of a root that the raw unit serves: the analysis and the format check share one lex and one parse (`docs/design/shared-unit.md`). The other `check/*` benches have roots with includes, which the unit does not serve, so they show the change only through the roots that expand to themselves |
| `check/workspace` | the 300 roots of the generated `ci` workspace: no finding, no drift | `oxabl check <dir>`: one pipeline for the walk |
| `check/workspace_include_findings` | the same, with 100 unused variables in each hot include (42,700 findings in includes, about 140 for each root) | `oxabl check <dir>` where shared includes have findings: the fold of include findings (`IncludeRows::add` in `oxabl_analyze`). Each row has 1 expansion, so no finding joins an earlier row. `oxabl check` of this workspace with the release binary: `IncludeRows::add` was 7.4% of the run with a key of a path and a message, and is 1.3% with a key of plain data |
| `check/include_findings_repeated` | one root with 60 procedures that each include a file of 100 unused variables: 100 rows with 60 expansions each | the fold where a finding joins an earlier row (5,900 of the 6,000 findings). `IncludeRows::add` is 6.7% of `oxabl check` of the same input with the old key and 2.0% with the new one. That gain is too small for CodSpeed to report as a change |
| `producers/scan` | 600 generated files of six kinds (`fixtures::shared_producers`): written `NEW SHARED` definitions, one with a `TRIGGERS` phrase, a file of an include, consumers with an include, classes with an include, files not read | the scan for `NEW SHARED` producers that the first `SHARED` question of `oxabl check`, `oxabl watch` and the workspace pass makes. The `check/workspace` benches have no `SHARED` consumer, so they do not run it |
| `format/file_end_to_end` | `lsp_bench.p` | `oxabl format`, Format Document: `FormatPipeline::format` from the text |
| `format/synthetic_mixed`, `format/synthetic_mixed_with_tokens` | a synthetic program of 40 repeated units | the formatter engine on a parsed tree: `format()` lexes the source itself, `format_with_tokens()` takes the tokens of the caller, as the pipeline does. The lex and parse are outside the timed loop |
| `navigation/definitions` | `lsp_bench.p` | one go to definition request: expansion, analysis, query |
| `navigation/links` | the `ci` root with the most includes | one document links request |
| `workspace_symbols/query` | the `ci` workspace, on disk | one `oxabl/symbolSearch` request after the workspace pass |
| `daemon_cycle/features_on_one_revision` | `lsp_bench.p` | an edit, then the diagnostics, semantic tokens, inlay hints, outline and document links of that revision. No schema is loaded, so the inlay hints have almost no work |
| `lexer/large_mixed/{lsp_bench,1mb}` | `lsp_bench.p`; the ten error-free `bench_parser_*` fixtures 40 times (1,048,400 bytes) | `oxabl conformance` |
| `parser/large_mixed/{lsp_bench,1mb}` | the same | `oxabl conformance` |
| `semantic/large/lsp_bench/{declare,resolve,check}` | `lsp_bench.p` with its includes expanded | `oxabl analyze` |
| `semantic/large/nested_blocks/{declare,resolve,check}` | 400 procedures with blocks 8 deep | the scope lookup of the resolve pass |
| `semantic/builtin_classes_twin/{declare,resolve,check,analyze_file}`, `semantic/builtin_members_twin/{declare,resolve,check,analyze_file}` | the programs of `builtin_classes` and `builtin_members` with each built-in type written as a workspace class of the package `twin`, served by an index from the rows of the built-in catalog (the setup fails when no member comes from the index) | the cost of the same members through the workspace index. The budget of the built-in fixtures is "at most the twin" (`docs/design/builtin-classes-steps.md`, "Cost") |
| `builtin_catalog/{members_named,type_named,member_name,decode}` | 2,000 (type, name) pairs drawn with a fixed seed from the shipped catalog; the decode of the shipped blob with every check | the reads of the built-in catalog, one thread, no disk |
| `nulls_budget/{wide_loop,failed_finds,fields}` | generated units past a work budget of `oxabl_nulls` (`crates/oxabl_nulls/tests/common/budget.rs`) | the lex, the parse, the analyses and the solve until the budget ends it |
| `format/long_type_list` | 8,000 statements with a comma, then one `ON` statement with 8,000 entries | the formatter engine with keywords in upper case: a question about each entry of a list must not look back over the statement or the file |
| `parser/temp_tables_v2` | `resources/bench_parser_temp_tables_v2.abl` | the parse of temp-table definitions |
| `parser/pipeline_with_includes_in_memory` | `bench_preprocessor_pipeline.abl` and its includes in memory | preprocess, lex, parse |
| `throughput/lex/{lsp_bench_expanded,1mb}`, `throughput/lex_parse/{lsp_bench_expanded,1mb}` | `lsp_bench.p` with its includes expanded; the input of `lexer/large_mixed/1mb` | `tokenize`, and `tokenize` then `parse_program` with the drop of the tree. Criterion prints MiB/s (`Throughput::Bytes` of the lexed text) |
| `throughput/front_end/lsp_bench` | `lsp_bench.p` and its two includes in memory | the preprocessor, then the lex and the parse of the expanded text, in MiB/s of that text |

`parser/temp_tables` measures the error recovery: its fixture names a field
`status`, which is a reserved keyword. Its input does not change, so its
history stays comparable. `parser/temp_tables_v2` is the corrected copy.
`parser/pipeline_with_includes` reads its includes from the disk, and the
Simulation instrument does not count system calls; the `_in_memory` bench is
the same input with no system call. The expansion of that input has two parse
errors, so both benches also measure error recovery;
`tests/fixtures_parse.rs` pins the two errors.

The counting allocator of the `oxabl_bench` and `daemon_features_bench` benches
adds a few atomic operations to each allocation. So their instruction counts
are not comparable with those of the older `lexer/*` and `parser/*` benches,
which use the plain system allocator.

### Rules for a new bench

- Put a new input in a new fixture with its own bench name. CodSpeed compares a
  bench by name, so a grown fixture reads as a regression of the old bench.
- Keep the CI benches small: the CodSpeed job has a time limit, and the
  Simulation instrument is about 50 times slower than the run. Use the large
  generated workspace locally.
- An input must parse with no error, or the bench measures the error recovery.
  `crates/oxabl_bench/tests/fixtures_parse.rs` parses every
  `resources/bench_*.abl`, the large inputs and `lsp_bench.p` after expansion.
- CodSpeed counts only the thread that runs the bench. A bench of code that
  uses worker threads must limit that code to one thread, or the workers' work
  is not in the number. `edit_pass_bench` calls
  `oxabl_daemon::methods::limit_pass_jobs(1)` for the workspace pass.
- A bench that shows or guards a speed-up must show a CodSpeed difference
  between the base and the change before it merges. A green check alone proves
  nothing.
- Read every file from an `InMemoryFileSystem`. CodSpeed marks a bench that
  reads the disk as "Dominated by system calls", and its number is too low.

### Run the benches

```sh
cargo bench -p oxabl_bench                                  # e2e_bench and large_bench (the library has no bench)
cargo bench -p oxabl_bench --bench e2e_bench -- check/      # one group
cargo bench -p oxabl_daemon --bench daemon_features_bench
cargo bench -p oxabl_daemon --bench hierarchy_bench       # the first and the next subtypes request
cargo bench -p oxabl_bench -- --warm-up-time 1 --measurement-time 3   # a quick run
```

## Memory

### Allocations of each bench

The benches of `oxabl_bench` and `daemon_features_bench` install a counting
global allocator (`oxabl_bench::alloc::Counting`, over the system allocator).
Before Criterion measures a bench, the bench runs one time to fill the lazy
statics and caches, then one time under `oxabl_bench::alloc::measure`, and
prints one row to stderr:

```text
memory check/file: 9974 allocations, 9521036 bytes requested, peak 3799126 bytes, retained 0 bytes
```

- `allocations`: calls of `alloc`, `alloc_zeroed` and `realloc`.
- `bytes requested`: the bytes of those calls. A `Vec` that grows counts each
  of its sizes.
- `peak`: the most bytes live at one time during the run, above the live bytes
  at its start.
- `retained`: the bytes still live after the run, above the live bytes at its
  start. Not 0 when the bench keeps what it made (the semantic passes return
  their tables).

Both runs happen also when a Criterion filter leaves the bench out.

Set `OXABL_BENCH_MEMORY=<file>` to append each row to the file as one JSON
object, to compare two commits. Give an absolute path: `cargo bench` runs each
bench in the directory of its crate.

```sh
OXABL_BENCH_MEMORY=$PWD/target/mem-before.jsonl cargo bench -p oxabl_bench -- --warm-up-time 1 --measurement-time 1
```

The counts are for the system allocator and do not depend on the time, so they
are the same on a loaded machine. They can differ by a few hundred between
machines, libc versions and Rust toolchains: compare two commits on the same
machine with the same toolchain.

### The heap of a strict check

A lint run keeps, for each program that a TX004 finding reached, the direct effects and calls of its units (`oxabl_pipeline::RunSummaries`, [`shared-unit.md`](design/shared-unit.md), "The TX004 pass"). Before, a first pass built the summaries of every program that a file ran. Without it, on the generated `medium` workspace with `enable = ["strict"]`, `check -j 1` (DHAT on a build with the system allocator, `--cfg oxabl_system_allocator`), the heap peak went from 84.9 MB to 63.1 MB and the instructions from 102.96 G to 87.94 G.

### The solves of `oxabl_nulls`

A solve joins the facts of the edges into a node on each visit, and a unit with many statements has a node with thousands of them: the `ERROR` handler of the routine, visited once in each sweep over the loops. Three rules keep the work of one edge small, in `oxabl_flow::dataflow`:

- `Analysis::unreached` skips an edge from a node that no path has reached, where the analysis can tell (`oxabl_nulls::values`, a dead fact). Guard: `a_visit_takes_one_raise_edge_however_many_lead_to_it`.
- The first edge of a visit is transferred into the joined fact itself, not into a copy that is then joined. Guard: `the_first_edge_into_a_node_is_not_joined`.
- A fact that owns buffers implements `clone_from` so that it keeps them. The derived `Clone` does not. Guards: `a_copy_into_a_set_keeps_its_buffer` and `crates/oxabl_bench/tests/nulls_solve_alloc.rs`.

On the generated workspaces with `enable = ["strict"]`, `check -j 1`, the instructions fell 5.8% on `medium` (124.5 G to 117.3 G) and 5.3% on `erp` (1,627 G to 1,540 G).

### The walks of the lint rules

A rule that walks the whole tree to look at one kind of expression costs about 0.6 G instructions on the generated `medium` workspace (`check -j 1`), whatever it then does: 0.5% of a strict check for each such rule. `RunShared::expressions` walks the tree once for a file and keeps its function calls, method calls, `NEW` expressions and subscripts, and six rules read it. On `medium` with `enable = ["strict"]` the instructions fell 2.6% (117.3 G to 114.2 G); the default check did not change (18.4 G).

A rule that reports at the use site also costs in includes: an include that holds one of its findings is analysed once more alone, with every context-free rule, to see which findings the include reports itself. On the same workspace these runs are 3.0 G (2.6% of the strict run, 133 includes). Running only the rules of the findings there would save at most 1.6 G (1.4%), because the rest is the expansion, lex, parse, semantic analysis, flow and scopes that the finding itself needs.

A new rule stays cheap when it reads what `RunShared` already has and walks nothing of its own:

- A rule that looks at one kind of expression reads its list, and registers with `FnRule::with_shared`. Add a kind to `ExpressionIndex` (`rules/expression_index.rs`) rather than a walk. Guard: `shared_walk.rs` in `crates/oxabl_lint/tests/integration` fails when a strict run walks the expressions of a file more than twice.
- A walk of statements only (`Visitor::EXPRESSIONS = false`) is much cheaper, about 0.2 G, and most rules need none: `RunShared::statement_lists` (`rules/statement_index.rs`) walks the statements once for a file and keeps them all in walk order, with a list of the `RUN`, `ASSIGN` and `IF` statements. A rule reads a list; add a list for a kind rather than a walk. A walk of its own is left for a rule that skips the statements under a block or reads the blocks around a statement. Guard: `shared_walk.rs` counts the statements that a strict run walks. A rule over the `IF` statements registers with `FnRule::with_shared` and reads:

  ```rust
  for stmt in shared.statement_lists(program, ctx).ifs(ctx.pools) {
      // Judge the one statement.
  }
  ```
- A rule gates on what it needs before it asks for any fact: a text test (`memptr-not-resized`), a type in the file (`lob-field-misuse`), a loaded schema (`extent-out-of-range`), an answer of the resolve pass (`undefined-symbol` and `unknown-table-or-field` walk a file only when `Semantic::references` holds a name that is unresolved for a reason that they report). The gate of the two rules took the default check of `medium` from 16.5 G to 15.3 G instructions, and of `erp` from 208 G to 191 G. Guard: `shared_walk.rs` counts their walks too.

### CodSpeed's Memory instrument

The job `codspeed-memory` runs the benches of `oxabl_lexer`, `oxabl_parser`,
`oxabl_bench` and `oxabl_daemon` with `mode: memory`. CodSpeed shows the
allocated bytes and the peak of each bench on the pull request, next to the
Simulation result.

### Allocation budgets

`crates/oxabl_bench/tests/alloc_budget.rs` lexes and parses
`resources/lsp_bench.p` (20,311 tokens) under the counting allocator, and
compares the allocations and the bytes with a budget. For the parse it also
compares the bytes that the returned `Program` keeps:

| Stage | Allocations | Bytes | Kept |
| --- | --- | --- | --- |
| lex | 1 | 310,284 | |
| parse | 26 | 687,145 | 655,477 |

The kept bytes include the capacity that the pools of the program do not use:
the parser sizes the pools from the number of tokens and does not shrink them,
and a shrink of the expression pool alone costs 4% of the instructions of this
parse. The statement pool holds 1,771 statements of 96 bytes in 2,031 slots.
The ASSIGN pairs and the RUN arguments are ranges of flat vectors of the same
pool, so a statement with a list of them costs no allocation of its own. The
lists of statement ids are ranges of one vector, so a block body costs no
allocation of its own.

The expression pool is sized at half the number of tokens. `lsp_bench.p` holds
8,259 expressions for 20,311 tokens, more than the third that the pool once had.
The vector then grew once, and a growth copies the whole pool unless the
allocator can extend it in place. That depends on the layout of the heap, so the
same parse cost 2% to 4% more or fewer instructions after an unrelated change
of the allocations before it (`parser/large_mixed/lsp_bench` in CodSpeed). Keep
the estimate above the density of `lsp_bench.p`, and check with callgrind that
`RawVec<Expression>::grow_one` does not appear in its parse.

The counts are the same on each run of one toolchain. The test fails when a
number is more than 0.5% above its budget. It also fails when a number is more
than 0.5% below its budget, and the message gives the new number: lower the
budget in the same pull request, so the gain stays. A new stable Rust can move
the counts (CI uses the newest stable). Then re-measure with
`cargo test -p oxabl_bench --test alloc_budget -- --nocapture` and set the
budgets to the printed numbers.

`crates/oxabl_bench/tests/builtin_catalog_alloc.rs` guards the reads of the shipped built-in catalog (no allocation) and the allocations and bytes of one `resolve_pass` of `tiny`, `medium` and `class_members` of `semantic_bench` (3, 4 and 35 allocations), with the band of `alloc_budget.rs`. A file with no built-in answer allocates what it did before the catalog. A test of the file compares its three sources with `semantic_bench.rs`.

`crates/oxabl_bench/tests/include_rows_alloc.rs` guards the allocations of the
fold of the findings in includes. It lints a root that includes a file of
unused variables, and counts the allocations of the lint run for two kinds of
finding:

| Finding | Limit | Now | With the old key (a cloned path and message) |
| --- | --- | --- | --- |
| makes a row (50 and 250 findings, one expansion) | 9 | 8.6 | 10.6 |
| joins the row of an earlier expansion (2 and 6 expansions of 50 findings) | 7 | 6.8 | 9.8 |

The guard counts allocations only. A slower hash or a longer key that
allocates nothing does not fail it. Find that cost with callgrind on
`oxabl check` (see "The command line"), and with the benches
`check/workspace_include_findings` and `check/include_findings_repeated`. A gain
of the size of this one is below the threshold of CodSpeed.

`crates/oxabl_bench/tests/slice_parse_alloc.rs` guards the parse of a slice of
the tokens of a file, which the scan for `NEW SHARED` producers does for each
`DEFINE NEW SHARED` statement. It parses one statement of more than 64 tokens alone, and
then from a slice of the tokens of a text of 320,664 bytes, and wants the same
allocations and bytes: 15 and 7,617. A parser that sizes a buffer from the
length of the source asks for 34,174 bytes for the slice.

### Type sizes

A `const` assertion holds the size of each type that a file has many of:
`Token` (12 bytes), `Span` (8), `NodeId` (4), `NameId` (4), `ExprId` (4), `ExprList`
(8), `StmtId` (4), `StmtList` (8), `AssignList` (8), `RunArgList` (8), `AssignPair`,
`RunArgument` and `DisplayItem` (8 each), `Identifier` (12), `Literal` (28),
`Expression` (40), `StatementKind` (72), `Statement` (96), `DataType` and `TypeSource`
(24), `ParameterType` (56), `OnKind` (56), `CreateTarget` (16), `Scope` (48),
`BindingMap` (80), `Symbol` (64), `Site` (32), the scope model's `Reference` (32), the
flow graph's `Node` (40) and `Edge` (16), the index's `CallSite` and `DependencyEdge`
(64 each) and the daemon's `KeptFile` (320). `FoldedNameId` is 4.

On 64-bit targets it also holds the semantic `Resolution` and `ResolvedType` (16 each, also in an `Option`), the flow graph's `Block` (392) and `Cfg` (272), the scope model's `RawRef` (184), `Buffer` (192) and `RecordRead` (160), the effects `FileEffects` (152), `Join` (176), `IndexChoice` (120), `UnitCall` (64), `Effect` (424), `Access` (120), `UnitEffects` (120), `FieldUse` (144), `RecordUse` (152), `TableNameUse` (72) and `UnansweredUse` (104), `Diagnostic` (176), `Label` (40), `Fix` (104), and the schema's `Table` (344), `Field` (328), `FieldDetails` (288), `Index` (128), `Sequence` (112), `Trigger` (80) and `IndexField` (40). On each target, `SchemaType` is 16, and the scope resolver's `Ref` is 36.

A type that grows does not compile. `Expression` is also `Copy` and has no drop glue.

The large ones were not made smaller, because the heap peak of a strict check of the generated `medium` workspace (84 MB) barely shows them: the growth of the `Block` vectors is 1.6 MB of it. 256 of the 392 bytes of `Block` are its four `Handling` entries, and 120 of the 424 bytes of `Effect` are its `access`.

Not taken: a `Token` of 8 bytes, with a `u16` length in place of the `u32` end. A prototype that clipped long tokens, so that a full one costs more, gave on `check -j 1` of the generated workspaces 1.0% more instructions on `medium` and 0.8% more on `erp`, and a heap peak 7.9% lower on `medium` but 1.5% lower on `erp`. The lexer and parser benches took 1.5% to 7.5% more instructions, except `cached_region` (29% less). The bar was 3% fewer instructions on `medium` or 5% less peak on `erp`. All work on tokens is about 3.3% of the instructions of that check, so another token layout has little to give.

To see the sizes of the variants:

```sh
touch crates/oxabl_ast/src/lib.rs
CARGO_INCREMENTAL=0 cargo +nightly rustc -q -p oxabl_ast --lib --target-dir target/nightly-sizes -- -Zprint-type-sizes \
  | grep -A4 'type: .statement::StatementKind'
```

#### Where the bytes are

The parse of `lsp_bench.p` keeps 655,477 bytes. The expression pool is the
largest part (10,155 slots of 40 bytes, 8,259 in use), then the statement pool
(2,031 slots of 96 bytes). The next steps, with the bytes each would save on
this input:

- `Expression` from 40 to 32 bytes (-81 KB). Put the four payloads wider than
  16 bytes in side pools of `ExprPool`, as `PreprocIfId` and `TypeArgsId`
  already are: `FunctionCall` and `MethodCall` (a `CallId`), `CanFind`, and
  the value of a decimal literal. Then `ExpressionKind` is 20 bytes. About 150
  match sites change (`FunctionCall` 65, `MethodCall` 26, `CanFind` 14, decimal
  literals 46), and a call node reads one more cache line.
- `Statement` from 96 to 88 bytes (-16 KB) needs `Method` (68 bytes of fields),
  `Class` (67), `DefineBuffer` (66) and `DefineParameter` (65) at 64 or less: a
  flags byte for the `STATIC`, `ABSTRACT` and `OVERRIDE` of a method and a
  boxed `EXTENT` fit the first. To 80 bytes, move `skipped_tail` (8 bytes in
  every statement, set in 4% of the statements of the mixed fixtures) to a pool
  of its own, with the names of all tails in one flat vector.
- `DataType` and `TypeSource` from 24 to 16 bytes: `DataType::Class(String)`
  makes both 24. A class name as a `NameId` in the name pool also saves one
  allocation for each class-typed declaration, and needs the pools at 38 sites.
  A `Box<str>` does not help: the enum still needs a tag.

## The generated workspace

`scripts/bench/gen-workspace` writes a synthetic ABL workspace. The same knobs
give the same files, byte for byte, on one platform (the file sizes use
floating point, so another libm can differ). Every file is synthetic. Every
root preprocesses and parses with no finding, `oxabl format` changes no
root and no include (`crates/oxabl_bench/tests/generate.rs`, on `ci` and a
small `erp`), and no generated declaration uses a reserved ABL keyword as a
name (`no_generated_name_is_a_reserved_keyword`, on `ci`, `medium` and
`erp`): the OpenEdge compiler rejects such a name. `--include-findings N`
writes N unused variables in each hot include, so each root that reads one
has findings in an include.

```sh
scripts/bench/gen-workspace --preset erp --stats          # the shape, no files
scripts/bench/gen-workspace --preset erp target/ws-erp    # write it
scripts/bench/gen-workspace --preset ci --programs 1000 target/ws-1000
```

| Preset | Files | Roots | Size | Use |
| --- | --- | --- | --- | --- |
| `ci` | 372 | 300 | 0.8 MB | `check/workspace`, `navigation/links`, `workspace_symbols/query` |
| `medium` | 1,502 | 1,040 | 21 MB | a quick local run, a tenth of `erp` |
| `erp` | 14,380 | 10,386 | 213 MB | the shape of a large real ERP code base |

The `ci` workspace does not change: the CodSpeed benches compare by name, so
`the_ci_workspace_does_not_change` in `tests/generate.rs` fails on a change of
one byte. A change of the generator that must change it updates the number in
that test on purpose.

### The `erp` preset

The knobs of `erp` come from counts that a scan measured on a large real
workspace of about 14,800 ABL files. The scan counted only. No name and no
source text left it. `--stats` prints the same numbers for a generated
workspace, and `the_erp_preset_has_the_shape_of_a_large_real_workspace` in
`tests/generate.rs` keeps the main ones inside a band.

| Measure | Real workspace | `erp` |
| --- | --- | --- |
| Roots (procedures and classes) | 10,386 (8,210 and 2,176) | 10,386 (8,210 and 2,176) |
| Files, bytes, lines | 14,832, 212 MB, 5.38 M | 14,380, 213 MB, 5.49 M |
| Lines of a root: p50, p90, p99, max | 178, 718, 3,151, 28,315 | 186, 717, 3,111, 22,231 |
| Lines of an include: p50, p90, p99, max | 176, 783, 3,345, 28,366 | 116, 663, 3,076, 26,709 |
| Includes a root reads directly: p50, p90, p99, max | 3, 7, 11, 27 | 4, 8, 12, 22 |
| Direct includers of an include: p50, p90, p99, max | 1, 5, 85, 4,925 | 2, 7, 52, 5,037 |
| Largest three direct fan-ins | 4,925, 3,616, 3,611 | 5,037, 4,525, 4,508 |
| Include files below a root: p50, p90, p99, max | 24, 41, 46, 70 | 21, 53, 72, 100 |
| Levels of nesting below a root: p50, p90, p99, max | 3, 4, 5, 6 | 3, 4, 6, 6 |
| Expanded lines of a root: mean, p50, p90, p99 | 3,418, 2,017, 8,492, 14,760 | 3,442, 3,003, 7,374, 12,387 |
| `&SCOPED-DEFINE`, `&GLOBAL-DEFINE`, `&IF` | 3,734, 497, 2,901 | 4,931, 22, 3,010 |
| `{&name}` references, `{1}` arguments | 40,428, 557 | 42,915, 540 |
| Temp-tables (files that have one), datasets | 18,886 (6,704), 233 | 16,924 (6,346), 212 |
| Internal procedures, functions, methods | 40,697, 7,237, 10,752 | 34,504, 6,844, 11,247 |
| `RUN`, `FIND`, `FOR EACH`, `NEW` class | 71,900, 93,653, 30,471, 8,525 | 66,363, 90,745, 31,941, 7,750 |
| `NEW SHARED` lines (files), `DEFINE SHARED` lines | 2,000 (447), 545 | 2,235 (447), 550 |

The test compares `&SCOPED-DEFINE` and `&GLOBAL-DEFINE` together (4,231 real,
4,953 generated), because the preset has few `&GLOBAL-DEFINE` lines.

The generator models these shapes, each with a knob in
`crates/oxabl_bench/src/generate.rs` (`Knobs`):

- **Sizes.** A root and an include have a size from measured quantiles
  (`Dist::Quantiles`). A class has methods of `method_lines` lines.
  `comment_bytes` adds a comment to the first line of each block, so the
  bytes for each line match.
- **Include fan-in.** The 22 hot includes (`hot`) have a size and a share of
  roots each. A pool include is read through a pick that leans to the first
  ones (`pool_skew`), so a few carry most of the fan-in, and about 900 of them are
  never read (795 in the real workspace). `hot_spread` makes a root that reads one big include read more
  of them.
- **Include nesting.** A hot include reads 7 to 14 small pool includes, and a
  pool include reads up to 2 others, down to `nest_depth` levels. So a root
  has many files below it, and few lines in most of them (`child_lines`).
  Chains of includes with a `{1}` argument go 6 deep. No root reads an
  include twice, through any depth, so no root defines a name two times.
- **Launchers.** A share of programs (`launcher_share`) are nothing but
  includes, and read up to 40 each. They make the largest units, as in the
  real workspace. They are also the files that the `SHARED` producer pre-pass
  expands, as are the classes with a `{&name}` (`class_directive_share`).
- **Directives.** `preprocessor_every` sets the `&SCOPED-DEFINE` and `&IF`
  blocks, and `ref_every` the `{&name}` references to a hot include.
- **Statements.** `mix` gives the weight of each kind of block: `FIND`,
  `FOR EACH`, `RUN`, `NEW` class, procedures and functions. `reference_skew`
  makes a few classes and programs the targets of most.
- **Temp-tables.** `temp_tables` and `temp_table_share` set how many files have
  a temp-table and how many each has. `dataset_every` sets the datasets.
- **`SHARED`.** `shared_producers` programs define `NEW SHARED` variables and
  a temp-table, and `shared_consumers` programs define the same `SHARED`.
  Producers are on even runnable programs and consumers on odd ones, never on
  a launcher. Each knob is an upper bound: a small `--programs` value gives
  fewer producers, and no producer gives no consumer. `--stats` prints the
  count of producer files. Every `SHARED` set has a producer.

What the preset does not model:

- A producer through an include (`{inc.i NEW}`). A producer is a program with
  `NEW SHARED` lines of its own.
- `IMPLEMENTS`, `PERSISTENT SET`, `RUN VALUE`, `PUBLISH`, `SUBSCRIBE` and
  `DYNAMIC-*` calls.
- The closure of a root is wider than the real one (the 99th percentile is 72
  files, the real one 46), and its median expanded size is 50% larger, with a
  thinner tail. The small includes are smaller than the real ones.
- A schema of 1,230 tables of 25 fields, but no real index shapes: every table
  has the one primary index.

## The command line

`scripts/bench/cli.sh` measures the binary that ships. It builds the release
binary, generates `big.p` (1 MB) and two workspaces below `target/bench-cli`
(one clean, one with findings in its hot includes), and runs `check`,
`format --check`, `conformance -j 1` and `explain`. It finds the binary
through cargo, so `CARGO_TARGET_DIR` is followed. An input is made again when
what makes it changed (a stamp file beside it holds a hash of the generator or
of the fixtures), and is written to a temporary name first, so an interrupted
run leaves no partial input.

```sh
scripts/bench/cli.sh                                  # every surface, every tool
scripts/bench/cli.sh --tools time --preset erp        # wall time and peak RSS on the erp workspace
scripts/bench/cli.sh --tools callgrind --only check-lsp,check-ws
```

| Tool | Binary | Numbers |
| --- | --- | --- |
| `time` (GNU `time -v`) | release (jemalloc) | wall time, peak RSS |
| `heaptrack` | release with `RUSTFLAGS="--cfg oxabl_system_allocator"` | peak heap, allocation calls |
| `callgrind` | release (jemalloc) | instructions; inclusive share and calls of `tokenize` and `parse_program`; self share of the allocator, of `memcpy` and of C library code with no symbols |

heaptrack and valgrind's DHAT see only the C library's allocator, and the
`oxabl` binary uses jemalloc. The flag `--cfg oxabl_system_allocator` builds the
binary with the system allocator for them. It is a flag and not a cargo
feature, so no dependent crate and no `--all-features` build can turn jemalloc
off. `cli.sh` builds that binary in its own target directory
(`<target>/system-allocator`) and stops when it still links jemalloc.

A missing tool comes from nixpkgs through `nix shell` when `nix` is on `PATH`.

Each surface has the exit status that its input gives: `check` exits 1 on
`lsp_bench.p`, `big.p` and the workspace with include findings
(`--include-findings`), and 0 on the clean workspace; `format --check` exits 1
on `big.p` and 0 on the workspace; `conformance` and `explain` exit 0. `check`
also exits 1 when it cannot read or analyse a file, so the status alone cannot
tell a finding from a failure. A run fails when a command exits with another
status, or writes a line to stderr that starts with `error:` (an analysis or
formatting failure, a file it cannot read). A failed run gives numbers for
less work, which look like a gain.

### The raw unit of a root

A root that expands to itself (no include, no directive, no reference) is lexed
and parsed once for its analysis and its format check (`RawUnit`,
`docs/design/shared-unit.md`, third slice). Instructions, callgrind, release
binary, base `edee92a0`: `check big.p` 586.5 M to 484.9 M (−17.3%); `check -j 1
src` of the generated `ci` workspace 722.8 M to 714.6 M (−1.1%, about 30 of 300 roots
expand to themselves); `check resources/lsp_bench.p -I resources` 44.22 M to
44.18 M (a root with includes, unchanged). `crates/oxabl/tests/cli_tests/check_lex_parse_counts.rs`
guards the counts. A change that lexes such a root a second time shows in
`check-big` of `scripts/bench/cli.sh` as `tokenize` going from 2 full calls to
3.

TX004 reads a callee only when it is about to report a `RUN` in a transaction
(`docs/design/shared-unit.md`, "The TX004 pass"). A workspace with no such `RUN`
measures none of that work.

### Read the numbers

- Wall time and RSS change with the load of the machine. Use them as a rough
  size only.
- Instruction counts from callgrind do not depend on the load. Compare two
  commits with them when the machine is loaded. `cli.sh` runs the walks
  (`check-ws*`, `format-ws`) with `-j 1` under callgrind: with several threads,
  each worker indexes some files again, as the threads happen to run, so the
  calls change between runs and the instructions by about 1%, and the walk
  costs about 20% more than with `-j 1`. With `-j 1` the call counts are the
  same on each run, and the instructions still change by about 0.5% (hash maps
  with a random seed). `time` and heaptrack use the default `-j`.
- `tokenize` and `parse_program` show the share of the run and the calls, as
  "N full + M small". A call is full when its caller pays, for each call, at
  least a tenth of what the most expensive caller pays: a lex or parse of a
  whole file. Some passes lex short pieces of text many times (the resolve
  pass, and the formatter's `apply_end_type`); these are the small calls. So
  on one file, "5 full" means that the command lexes the file five times. In a
  walk, the count is not a number for each root: the index lexes and parses
  the includes too (`index_parsed`), so read the callers.
  `callgrind_summary.py` without `--row` names each full caller with its calls
  and its share.
- When the C library has no symbols, `memcpy` shows as an address. Its cost is
  then in the column `unnamed libc self`.

### Callgrind by hand

```sh
cargo build --release -p oxabl
valgrind --tool=callgrind --callgrind-out-file=target/check.out target/release/oxabl check resources/lsp_bench.p -I resources
callgrind_annotate --inclusive=yes target/check.out | head -40      # inclusive cost
callgrind_annotate --tree=caller target/check.out | grep -B8 '\*  ???:oxabl_lexer::tokenize '   # who calls it, how often
python3 -I scripts/bench/callgrind_summary.py target/check.out      # the summary of cli.sh, as JSON
```

To count only one stage, use `--toggle-collect='*parse_program*'`.

### MiB/s of each stage on a workspace

The example `front_end_throughput` of `oxabl_bench` reads a workspace into
memory, then preprocesses, lexes and parses each root (`.p`, `.w`, `.cls`) on
one thread with the include paths `<dir>` and `<dir>/src` of a generated
workspace. It prints the time and the MiB/s of the expanded text of each stage,
and a hash of every token's kind and span, so two builds can be shown to lex a
workspace to the same tokens. The third argument stops each root after
`preprocess` or `lex`; the difference of the instructions of two runs is the
cost of one stage, which the load of the machine does not change. With `tree`
it also prints a hash of the `Debug` text of every tree, so two builds can be
shown to parse the same trees.

```sh
cargo build --release -p oxabl_bench --example front_end_throughput --bin gen-workspace
target/release/gen-workspace --preset erp /tmp/erp
target/release/examples/front_end_throughput /tmp/erp 1          # every stage
perf stat -e instructions:u target/release/examples/front_end_throughput /tmp/erp 1 lex
```

## Why a check needs more CPU time on many threads

`check` on the `erp` workspace, release build, on a virtual machine with 24 cores and one thread for each core, with other work on it (load 9 to 17). Five alternated runs, smallest and median:

| `-j` | 1 | 2 | 4 | 8 | 16 | 24 |
| --- | --- | --- | --- | --- | --- | --- |
| wall, s | 25.7 / 27.0 | 13.0 / 14.3 | 6.9 / 7.0 | 3.50 / 3.76 | 2.18 / 2.24 | 1.60 / 1.81 |
| CPU, s | 25.5 / 26.7 | 26.7 / 29.2 | 28.2 / 28.4 | 28.8 / 30.0 | 30.0 / 31.5 | 30.0 / 30.7 |
| peak RSS, MB | 99 | 131 | 185 | 273 | 343 | 434 |

The CPU time at `-j 8` is about 12% above that of one thread. It is not a cost of the threads in one process:

- The user instructions are equal (226.8 G and 227.0 G), so nothing spins.
- One check takes a median of 78.6 G user cycles with `-j 1`, 80.2 G with `-j 8`, and 79.5 G when eight separate `-j 1` processes run at once. Locks, the atom set, the allocator and shared cache lines cost little or nothing that this can see.
- A program that only computes needs about 9% more CPU time for each of eight copies than for one (median; load 25). That is the clock of the host.
- The threads share the last-level cache. Its misses are the same at `-j 1` and `-j 8` within the spread (medians 244 M and 258 M), and fewer than for separate processes (302 M for each).
- The kernel time grows by 0.5 s. No thread waits: eight times the wall time is about the CPU time, not above it by more than the spread.

So measure the cost of many threads against that of as many processes (`perf stat -e cycles:u`), not against one thread. A machine with two threads for each core adds the cost of two threads on one core, which this host cannot show.

Tried on `check -j 8` and left out, each under 2% of the wall and CPU time (measured on a busier host, not repeated): the jemalloc settings `narenas`, `percpu_arena`, `thp`, `metadata_thp`, `dirty_decay_ms`, `tcache_max` and `background_thread` (`narenas:8` lowers the peak RSS by 13% and no time); buffers that a worker keeps from file to file (the whole allocator is 2.5% of the cycles); fewer `statx` calls (all kernel time is 2.8% of the CPU time); a different order of the files.

## The lexer

The lexer finds the end of each word (`crates/oxabl_lexer/src/scan.rs`) and
asks the keyword matcher (`crates/oxabl_lexer/src/keywords.rs`) for its kind.
On the `medium`
workspace, 8.6 M of the 18.2 M tokens of the expanded text are words, so the
matcher runs for about half of the tokens.

The matcher is a hash table that a `const fn` builds at compile time from the
generated `SPELLINGS`. Instructions of the lex (`perf stat -e instructions:u`,
`front_end_throughput` with `lex` minus the same with `preprocess`, release
build, the `erp` workspace of 1,320 MiB of expanded text and 239.7 M tokens):
50.15 G with the old `(length, first byte)` jump and a `memcmp` for each
spelling, 42.92 G with the table (−14.4%). Under callgrind on the `medium`
workspace, `tokenize` went from 3,757 M to 3,222 M instructions, and the
matcher with its caller from 1,049 M (121 for each word, a third of them in
`memcmp`) to about 600 M.

`tokenize` inlines `read_next_token`, and with it the whitespace skip and the
read of a word; every other token goes to `read_next_kind`, which stays out of
line. On the `erp` workspace this cut the cycles of the run that stops after
the lex by 9.7% (15.98 G to 14.43 G, `perf stat -e cycles:u`, under load) and
its instructions by 3.5%: a call and a return for each word, with the six
registers that the large function saved, cost more cycles than instructions.

Tries that did not help: integer compares in the old buckets (`match` on the
folded words) cost as much as the `memcmp`, because the fold of each byte and
the masks cost as much as the calls; and `#[inline(always)]` on the whole of
`read_next_token` with `read_next_kind` inlined in it, which added 5% to the
instructions of `tokenize`.

### The end of a word

ABL words and lines are short. In a 50 MiB expanded `erp` text of 8.9 M tokens,
words are 49% of the bytes with a mean length of 5.9 (80% are 8 bytes or less),
89% of the runs of white space are one byte, and block comments (mean 37 bytes)
are 20% of the bytes.

`scan::plain_word_end` reads the first 8 bytes of a word one at a time. Where
the target has vector compares in its baseline (x86_64, aarch64), it then
classifies 16 bytes at once. The block form is plain Rust on a `[u8; 16]`
with no branch or table, which the compiler turns into vector compares, so it
needs no intrinsic, run-time detection or `unsafe`. The intrinsics of
`std::arch` are not an option: a call of one is `unsafe` outside a function with
`#[target_feature]`, also when the build target has the feature. Other targets,
wasm32 among them, keep the byte loop, which is also the oracle of the block
form. With the two changes below, the lex of the text above costs 14% fewer
instructions (callgrind, 1,641 M to 1,409 M) and about 10% less time (83-87 ms
to 76-77 ms):

- a token offset is a truncation, not a `u32::try_from`: each constructor of
  `Lexer` asserts that the source length fits;
- the rule that a text which ends in a `&DEFINE` value gives `PreprocEnd` before
  `Eof` is tested where the end is read, not after each token.

The head of 8 bytes is there for time, not for instructions. With blocks from
the first byte, the next token starts only when the run length of the block is
computed. The byte loop has a branch for each byte, so the branch predictor runs
ahead. The head is a counted `for` that the compiler unrolls, with a branch for
each place. The same head written as a call of the scalar loop on a slice was
slower than no head. With the unrolled head, the lex of the text above takes
about 4% less time than with blocks from the first byte, and 1% more
instructions; on the `lex/1mb` input of `throughput_bench` it takes about 11%
less time. Measure both forms again before you change this loop.

The time of the lex of `lex/1mb` also moves by 25% with the place of the code
in the binary, so compare two forms of it in more than one build (for example
also with `RUSTFLAGS="-C llvm-args=-align-all-functions=6"`).

A crate with `unsafe` intrinsics was not made. The one waste left in the block
scan is that the compiler reads the vector back through the stack instead of one
`pmovmskb`, at most about 2% of the lex, and an AVX2 block of 32 bytes has
nothing to skip in words of 6 bytes.

Tries that did not pay, in instructions of that lex (1.38 G after the changes
above, measured before the head of 8 bytes): a fast path for no white space or
one space before a token (+30 M); one dispatch for white space and the first
byte of a token (+29 M, same time); a push loop bounded by the capacity of the
vector (+36 M); `read_next_kind` inline (-16 M, 1%, and it is then copied into
the iterator); one branch for the compares of the keyword probe (+2 M); a
16-byte head before the `memchr3` of a string (-3 M); a 64-byte head before the
`memchr2` of a comment (+5 M).

## The expanded text

`PreprocessedFile::to_text` writes one `String`, sized from the lengths of the
chunks of the span tree. It grew a buffer, copied it into an `Arc<str>`, and
most callers copied it again. A run of `front_end_throughput` that stops after
the preprocessor takes about 5% less time on a 50 MiB `erp` text. Callgrind
shows 11% fewer instructions, more than the gain in time, because it counts a
`rep movsb` copy byte by byte.

Reused buffers for tokens and pools were not built again. In `check` of that
text with one thread the page faults are few (3,142 minor faults), `memset`
does not show in the profile, and `tokenize` sizes its vector once.

### The include text of the expanded text

Most of the expanded text of a workspace is include text that another root expanded to before. `ExpandedFile::tokenize` copies the tokens of such a region (`oxabl_lexer::TokenCache`, `crates/oxabl_lexer/src/regions.rs`, `docs/design/shared-unit.md`): the `cached_region` bench copies at 5.6 GiB/s, the lexer reads the same text at 0.8 GiB/s. On the `erp` workspace 35,917 regions are copied, 1.1 GiB of its 1.3 GiB of expanded text is not lexed, and `check` takes:

| `oxabl check` | before | after |
| --- | --- | --- |
| instructions (callgrind), `-j 1`, `medium` | 21.15 G | 19.32 G (−8.6%) |
| user-space instructions (`perf_event_open`), `-j 1`, `erp` | 256.6 G | 231.6 G (−9.7%) |
| CPU time, `-j 8`, `erp`, median of 9 | 31.0 s | 29.3 s (−5.4%) |
| peak RSS, `-j 8`, `erp`, median of 9 | 278 MB | 289 MB (+4.2%) |

The times are from a loaded 24-core host and only their order of size holds. One cache serves all threads. A hit takes a read lock and a hash and a compare of the region.

Tries, on the same workspaces:

- A cache for each worker thread needs its bytes once for each thread. With 2 MiB each it used no less CPU time than one shared cache of 8 MiB; with 64 MiB each the peak RSS was 1.9 times that of no cache.
- A limit of 64 MiB copies no more than 8 MiB does, and adds 45 MB to the peak RSS of `erp`. 2 MiB copies as much as 8 MiB there; the limit leaves room for a codebase with more includes.
- A run kept at the first sight of a text saved as much as one kept at the second (19.30 G and 19.33 G on `medium`, measured with all else equal). The second sight is kept: a text with arguments of its own then does not hide the includes inside it.
- The top-level includes alone saved as much as every depth on the generated workspace (19.31 G). Every depth is named, for include text whose outer include differs in each root.
- A least region of 512 bytes, 2 KiB or 8 KiB gave counts within 0.5% of each other; 2 KiB was the lowest.

The preprocessor also scans the text of an include again for each root. That is not kept by text. On `erp` the scan (`process_source`, `skip_comment_body` and their `memchr` calls) is at most 2.4% of the instructions of `check -j 1` (240 G under callgrind), and 2.2% on `medium`. A kept list of the places of the directives would remove the `memchr` calls and the skip of the comments, which are 1.3% on `erp`, less the hash and compare of each include. It would not remove the work at each directive and reference, which is in the rest.

### The statements of the include text

The parse of such a region is copied too (`oxabl_parser::StatementCache`, `docs/design/shared-unit.md`, "A statement cache for shared include text"). On the `erp` workspace `parse_program` was 71.4 G of the 233.1 G instructions of `check -j 1`, and the expanded roots were 53.3 G of it. `check` takes:

| `oxabl check`, `erp` | before | after |
| --- | --- | --- |
| user-space instructions (`perf_event_open`), `-j 1` | 233.1 G | 212.2 G (−9.0%) |
| CPU time, `-j 8`, median of 7 | 46.6 s | 43.3 s (−7.0%) |
| peak RSS, `-j 1`, median of 15 | 144 MB | 149 MB (+3.5%) |
| peak RSS, `-j 8`, median of 7 | 209 MB | 215 MB (+2.9%) |

The times are from a loaded 16-thread host and only their order of size holds.

Tries, on the same workspace, at `-j 1`:

| Limit of the cache | instructions |
| --- | --- |
| 3 MiB | 212.2 G |
| 4 MiB | 208.1 G |
| 6 MiB | 206.9 G |

- 3 MiB is the limit. With 4 MiB and more the peak RSS of one of the measured cases was more than 5% above that of no cache (8 MiB: +7% at `-j 1`).
- A run too large for the cache is remembered, so that no later root records it again. Recording costs instructions and saves none when the run is not kept.
- In a simulation of the cache, a least region of 512 bytes kept no more than one of 2 KiB.

## The parser's expressions

The expression grammar has a function for each level: `parse_or`,
`parse_and`, `parse_comparison`, `parse_additive`, `parse_multiplicative`,
`parse_unary`. Each level parsed its first operand through the level below,
so every operand went down and back up through all of them, with a call and a
check of the next token at each one, also when no operator followed, which is
the case for most operands. Each entry level now parses its first operand with
`parse_unary` and returns it at once when the next token cannot go on with a
binary expression at any level (`binary_operator_follows`); otherwise it goes
on with the first operand through `parse_<level>_from`, the old body.
`every_binary_form_goes_on_after_its_first_operand` in
`crates/oxabl_parser/src/parser/tests.rs` fails when a level reads a token as
an operator that the check misses.

On the `erp` workspace the parse took 9.1% fewer instructions (84.20 G to
76.51 G, `perf stat -e instructions:u`, the run that parses minus the run that
stops after the lex) and 28% fewer branch misses; the parse went from 151 to
175 MiB/s under load. The trees are the same: `front_end_throughput <dir> 1
tree` gives the same hash of the `Debug` text of every tree before and after,
on the `medium` and the `erp` workspaces.

## The parser's cursor, names and tables

A second round on the parser, measured the same way (`perf stat -e
instructions:u` on `front_end_throughput <erp> 1 parse` minus the same run
with `lex`, one thread, the trees and the tokens checked with the `tree` stop
on `medium` and `erp`). The parse went from 72.22 G to 55.10 G instructions
(−23.7%), and its branch misses from 77 M to 56 M:

| Change | Parse instructions (erp) |
| --- | ---: |
| `Parser::cur`, a copy of the token at the cursor that `advance` and `seek` keep, in place of a clamped, bounds-checked read of the slice for each check | −9.0% |
| the name interner: a hash of at most two words for a name of up to 16 bytes, and an open-addressing table of `(id, start, length)` slots, with no hashbrown, no FxHash and no `memcmp` for a short name | −4.0% |
| `advance` gives the token from `cur` and walks the comments from the token it loaded | −2.2% |
| `can_be_identifier` and `binary_operator_follows` read a `[bool; Kind::COUNT]` table built at compile time from `Kind::ALL` | −3.2% and −2.4% |
| the rare forms of `parse_unary`, `parse_primary_inner` and `parse_ternary` out of line, so the common path is a jump with no saved registers | −2.9%, −1.9% and −0.8% |

Every rewind goes through `Parser::seek`, which keeps `cur`; a debug assertion
in `peek` checks the copy against the slice. A release build with
`debug-assertions` on parses the `medium` and `erp` workspaces with no failure.

Tries that did not help, with the numbers:

- A statement pool sized from the count of periods that end a statement, in
  place of one slot for 10 tokens. The vector then never grew on `erp`, but the
  count cost more than it saved: +1.7 G instructions with a scan of the bytes
  and +2.5 G with a scan of the tokens, and no difference in cycles. The copy
  of a growth is `rep movsb` in glibc, a few instructions, so callgrind (where
  `memcpy` is a loop) shows a gain that a native run does not.
- `ParseResult` with a boxed `ParseError`, so a result fits in two registers:
  −0.3% instructions and no difference in cycles.
- `prev_end` kept by `advance` in place of a scan back over comments: −0.7%.
  The parser keeps the scan, which needs no state that a rewind must restore.
- `parse_postfix` split at its first token (−0.1%), the `CASE` branches
  gathered on the stack (−0.1%), `NameInterner::intern` inlined in the parser
  (−0.2%), and a digit loop in front of `str::parse` for an integer literal
  (no gain).
- The hash of a name of more than 16 bytes out of line, so that `intern` saves
  fewer registers: 0.7 M instructions of a parse of 2.0 G (0.03%).
- Reuse of the token vector and the pools across the files of a worker. Under
  jemalloc, the allocator of the release binary, the allocator takes 3.3% of
  the samples of the whole front end (`perf record`), and the parse adds 21 k
  page faults on `erp` (128 k under glibc); the change to every batch driver
  was not made for that.

## Profile-guided build

`cargo xtask build-pgo` builds `target/pgo/oxabl-pgo`: an instrumented `dist` build (`-Cprofile-generate`), a training run, a weighted `llvm-profdata merge`, and a second `dist` build with `-Cprofile-use`. It takes about 18 minutes on a 24-core host (two fat-LTO builds). The released Linux binary is made this way: the `binary` job of the release workflow runs it in the musl build container (`OXABL_PGO=1 ./scripts/build-musl.sh <out dir>`), and uploads the result only when the identity check passes. `--out <dir>` must name a new directory, an empty one or one that an earlier run made (it holds a `.build-pgo` file), because a run removes `raw` and `work` below it.

### Building a release binary again

A training run is not repeatable to the byte, so two builds with their own training differ. The build with a given profile is repeatable: a clean second build of the musl binary with the profile, compiler, container image and paths of the first gave the same bytes (one machine, one day). So a release publishes `oxabl-x86_64-unknown-linux-musl.profdata` beside the binary. To make the binary again, check out the release tag and run:

```sh
OXABL_PGO=1 OXABL_PGO_PROFDATA=oxabl-x86_64-unknown-linux-musl.profdata ./scripts/build-musl.sh <out dir>
sha256sum -c oxabl-x86_64-unknown-linux-musl.sha256   # the file of the release, in <out dir>
```

The script pins the compiler by the image tag, not the packages that `apk` adds (`musl-dev` holds the C library that is linked in). A later build can differ for that reason alone. `build-pgo --use-profile <file>` does the same outside the container.

### Requirements

`llvm-profdata` of the LLVM major version of `rustc` (`rustc -vV`), from `rustup component add llvm-tools` or the `LLVM_PROFDATA` variable. The command refuses another major version, because the compiler refuses its profile after the whole training run. A build with `--use-profile` does not need `llvm-profdata`. `python3` runs the language server session. The command passes `--target <host>` to both builds. Without it, cargo gives the flags to the build scripts and procedural macros too, and they write a profile of their own into the same directory.

### The training list

Training must cover each code path that is shipped: a path with no profile loses its inlining and layout, and a build can then be slower than a build with no profile. `TRAINING` in `xtask/src/pgo.rs` is the list. Change both together.

The commands run on these inputs:

- Workspaces that `scripts/bench/gen-workspace` generates (preset `ci` by default, `--preset` changes it), with and without findings.
- The ABL fixtures of the repository with the schema of the `oxabl_effects` tests (weight 10).
- The benchmark inputs of `resources`, each as a program of one workspace (weight 10).
- `resources/lsp_bench.p` in the checkout, for the `check-file` and `format-check-file` commands.

The generated workspaces alone are not enough: their code repeats a few forms many times. A binary trained on the `ci` workspace only ran up to 2.2% more instructions than the regular build on large real-world codebases kept outside the repository. The inputs with varied code are small, so their profiles count 10 times in the merge. Otherwise the code that only they reach counts as cold, and the compiler optimizes it for size.

| Command | Path it covers |
| --- | --- |
| `check -j 1 src` | the walk on one thread, no findings |
| `check src` | the walk on all cores, no findings |
| `check -j 1 --include-findings src` | findings, include rows and sorting, one thread |
| `check --include-findings src` | the same on all cores |
| `check resources/lsp_bench.p -I resources` | one file |
| `format --check -j 1 src`, `format --check src`, `format --check resources/lsp_bench.p` | the formatter on one thread, all cores and one file |
| `build --plan --probe --json --all` | the build planner with the fake AVM |
| `check` with the `strict` and `schema` rules on the generated workspaces, `-j 1` and all cores, text and `--json` | the strict rules on regular code, with and without findings |
| `check .` on the fixtures, text and `--json`, default rules and `strict` | rare statements, parse errors, includes with arguments, the schema |
| `check .` on the benchmark inputs, text and `--json`, default rules and `strict` | long and dense programs |
| `scripts/bench/pgo-train-lsp.py` | one language server session: open, 11 requests, edit and `documentSymbol` for each of 8 files, `workspace/symbol`. It waits for the diagnostics of each open and edit, so `compare-binaries` records the same ones in each run |

The daemon of the language server writes its profile only when it exits normally, so the script sets `OXABL_DAEMON_IDLE_TIMEOUT=1s`, sends `shutdown` and `exit`, and waits for the daemon to end. The command fails when fewer than one profile file for each training command and two for the session exist. Paths that no command covers: `conformance`, `explain`, `fix`, `rename`, the debugger, the compile views, and the remote cache.

### The identity check

`cargo xtask compare-binaries <a> <b>` runs both binaries from the same path on the same files, and fails when an exit status, stdout, stderr or a written file differs. The release compares the regular musl binary with the profile-guided one before it uploads: a difference fails the job, which names it, and nothing is uploaded.

It runs `check` (text and `--json`, the default rules and `strict`, `-j 1` and all cores), `format --check` and the files that `format` writes, `build` with the fake AVM (`--plan`, `--report`, `--events` and the r-code tree), `effects`, `doc --json`, `db diff` and one language server session, on generated `ci` and `medium` workspaces with and without findings and on the ABL and `.df` fixtures of the repository. A case names the exit statuses of a run that did its work, so two binaries that fail alike do not pass.

Some text differs between two runs of one binary. The command masks it and prints each mask: build ids, times in milliseconds, the duration of a build, the time of the probe, thread ids in a panic message, the worker and the order of the events of `build --events`, and the order of the lines on stderr. It does not compare `.oxabl/` and the log of the fake AVM. Before you add a mask, show that one binary differs from itself there.

The daemon socket of the language server case is below `XDG_RUNTIME_DIR`, else `TMPDIR`. Keep that path short.

### The result

`scripts/bench/pgo-compare.py <base> <pgo> target/pgo/work` runs both binaries in turns on each surface and prints the ratio of user-space instructions (`perf stat`) and of the median wall time (`hyperfine`). The `big` surfaces need `target/pgo/work/big.p`: the `resources/bench_parser_*.abl` files, 40 times. The measurement below is of version 11.0.0 with the `remote-cache,self-update` features (gnu 3 runs, musl 5 runs), on a 24-thread host that had other work, so it gives the instructions only. A ratio below 1 is a gain.

| Surface | Trained | gnu instructions | musl instructions |
| --- | --- | --- | --- |
| `check -j 1 src` | yes | 0.879 | 0.879 |
| `check src` | yes | 0.883 | 0.877 |
| `check -j 1 --include-findings src` | yes | 0.910 | 0.918 |
| `check --include-findings src` | yes | 0.912 | 0.919 |
| `check resources/lsp_bench.p -I resources` | yes | 0.899 | 0.900 |
| `format --check -j 1 src` | yes | 0.915 | 0.917 |
| `format --check src` | yes | 0.898 | 0.922 |
| `format --check resources/lsp_bench.p` | yes | 0.924 | 0.928 |
| `build --plan --probe --json --all` | yes | 0.787 | 0.923 |
| `explain resources/lsp_bench.p -I resources` | no | 0.929 | 0.918 |
| `conformance -j 1 big.p` | no | 0.909 | 0.900 |
| `check big.p` | no | 0.932 | 0.932 |
| `check -j 1 src` with `strict` | yes | 0.909 | 0.903 |
| `check src` with `strict` | yes | 0.910 | 0.904 |
| `check schema/app.df` | no | 0.932 | 0.969 |
| `format --check schema/app.df` | no | 0.984 | 0.983 |
| `doc --json src` | no | 0.954 | 0.948 |
| `effects --index-report src` | no | 0.903 | 0.897 |
| `effects --relations --json src` | no | 0.904 | 0.898 |
| `db diff --format df empty.df schema/app.df` | no | 1.002 | 1.009 |

The released musl binary gains as the gnu binary does: 7 to 12% fewer instructions on the trained commands, and 2 to 10% fewer on the others, except `db diff`. `db diff` is the worst case, at 0.9% more, which is below the limit of 2% that a path may lose. The profile-guided musl binary is 55,044,680 bytes and the regular one 52,751,920 (+4.3%).

The generated workspaces do not stand for real code, so the musl binary is also measured on two large real-world codebases kept outside the repository, which are not in the training. Instructions of `check --json . -j 4`, profile-guided against regular:

| Codebase | default rules | `strict` |
| --- | --- | --- |
| first | 0.930 | 0.924 |
| second | 0.930 | 0.935 |

A training on the `ci` workspace only gave 1.010, 1.016 (first) and 0.948, 1.022 (second). Measure real code again before you change the training list.

### Windows

The released Windows binary is the regular `dist` build. A profile-guided one needs these changes first:

- `build-pgo` looks for `llvm-profdata` in the sysroot and for the built `oxabl` without the `.exe` suffix.
- `scripts/bench/pgo-train-lsp.py` reads `/proc`, and it moves the runtime directory with the XDG variables only, not `LOCALAPPDATA`.
- `compare-binaries` has the same limit on the runtime directory, and it has not run on Windows.
- The `windows-binary` job would build three times in place of once (regular, instrumented, profile-guided) under a limit of 60 minutes.

### Allocator: jemalloc and mimalloc

Tried with a local patch (`mimalloc` 0.1.52 as the global allocator under `--cfg oxabl_mimalloc`), `dist` builds, with and without THP. THP is switched off for a whole process with `prctl(PR_SET_THP_DISABLE)` before `exec`, the same for both allocators. Median wall time and peak RSS:

| Input | jemalloc | jemalloc, THP off | mimalloc | mimalloc, THP off |
| --- | --- | --- | --- | --- |
| `check resources/lsp_bench.p -I resources` | 10.0 ms, 18 MiB | 9.9 ms, 11 MiB | 9.9 ms, 17 MiB | 9.5 ms, 11 MiB |
| `check big.p` | 103.8 ms, 72 MiB | 123.8 ms, 57 MiB | 102.7 ms, 101 MiB | 134.7 ms, 67 MiB |
| `check src` in the `erp` workspace | 1819 ms, 658 MiB | 1778 ms, 453 MiB | 1760 ms, 1113 MiB | 1852 ms, 732 MiB |

mimalloc does not win: its wall time is the same within the noise (3% on `erp`, where the minimum differs by 2%), and its peak RSS is up to 69% higher. THP off saves 30 to 40% of RSS but costs 19% of wall time on a 1 MB file, where page faults of 4 KiB pages show as system time. jemalloc with the default THP stays.

## Other parsers

`scripts/bench/compare/compare.sh` parses one tree with oxabl and with the two maintained Proparse lines (Riverside's, which its VS Code extension bundles, and Consultingwerk's), and prints the wall time, the peak RSS and the failed files of each. `scripts/bench/compare/README.md` says what each harness calls and how to read the numbers: compare warm JVM passes, give the failed files of each tool, and run on a tree that compiles.

## The schema load

A process that loads the `.df` files of `[workspace.schema]` parses them, or
reads the schema cache (see [the schema cache](overview.md)). The cost is large
for a project with thousands of tables, and it is the same for each command, so
it decides the time of a `check` of one file. `cli.sh` sets
`OXABL_SCHEMA_CACHE=off`, so each run parses the schema and two commits compare.
To measure a run that reads the cache, unset `OXABL_SCHEMA_CACHE` (only `off`
has a meaning), set `OXABL_SCHEMA_CACHE_DIR` to an empty directory, and set
`OXABL_CACHE_MODE=developer` (the cache is off in any other mode, and `CI`
selects another mode). Run the command once (it writes the entry), and measure
the second run.

Instructions of `oxabl check` of one file (callgrind, release binary, rustc
1.100.0):

| Input | Before | Parse, no cache | First run (writes the entry) | Next runs (read the entry) |
| --- | --- | --- | --- | --- |
| 5 `.df` files, 3,000 tables, 25,300 fields (copies of `sp2k.df` with new table names), a program of 3 lines | 436.8 M | 334.8 M | 395.2 M | 131.1 M |
| the `erp` preset (1,500 tables, 30,000 fields), `src/app/m0/p0.p` | 3,580 M | 3,525 M | 3,521 M | 3,411 M |
| the `ci` preset, `check -j 1 src` (40 tables) | 1,229.8 M | 1,225.7 M | 1,229.6 M | 1,222.5 M |
| `check big.p` (no schema) | 1,275.3 M | 1,266.7 M | | |

The other rows were measured before the entry got its hash. The hash adds about
14 M for 4 MB of entry (blake3), so a later run of the `erp` row costs a little
more than the table says (the entry is larger there).

The `.df` files of a real project have more attributes for each field than the
generated ones (`LABEL`, `HELP`, `COLUMN-LABEL`, `VIEW-AS`), so the parse costs
more there, and the cache gains more. The parser makes no string for the
keywords any more, and the cache costs the hash of the `.df` files and the
encode of the entry on the first run. A later run hashes the entry again to check
it. On Linux and macOS, the build is identified by the size, the times and the
inode of the executable, not by a hash of its bytes: that hash costs about 15 ms
in each run, more than the cache saves. On other systems it is the hash of the
bytes, made at the first schema load, so a run that loads a schema there pays
those 15 ms.

The bench `load_files_cached:sp2k` of `crates/oxabl_schema` (in memory) is the
decode of an entry: 134 µs, against 353 µs for `load_files:sp2k`, which parses.
`parse_df:sp2k` went from 373 µs to 296 µs.

A loaded schema lives for the whole run, so its vectors have no spare capacity: the merge grows the fields and the indexes of a table once for the records of the table that come together, and a load shrinks what is left. The exact size is taken only when it at least doubles a vector: without that rule, 1,000 fields each of two tables that take turns asked for 330 MB (`crates/oxabl_bench/tests/schema_load_alloc.rs` guards it). For 1,000 tables of 20 fields with the attributes of a full dump, this took the retained heap of a load from 13.7 MB to 8.8 MB, its peak from 25.7 MB to 23.1 MB and its instructions down by 0.2%. A test in `crates/oxabl_schema/tests/schema_api.rs` asserts that the capacity is the length.

Not taken: a box for the description, the validation and the column label of a field. By the struct sizes it saves 8% to 19% of the rest, less than the 25% that it had to save, because a full dump sets `FORMAT`, `LABEL`, `INITIAL` and `HELP` on almost each field, and those stay in `Field`.

The test `crates/oxabl/tests/cli_tests/schema_cache.rs` is the guard: a test build counts
the schema files that a run parses, and the second run of a command must parse
none.

## File discovery and file reads

Discovery is the walk of `oxabl_workspace::discovery`: `walkdir`, one thread,
the output sorted. A read is `EncodedFileSystem::read`: `std::fs::read`, then
the decode. They are a small part of a run, so they stay as they are.

The share of a run, on the generated `medium` and `erp` workspaces
(`oxabl check src`, release binary, warm page cache, Linux, btrfs):

| Part | Input | Cost |
| --- | --- | --- |
| The walk | `erp/src`, 10,386 roots | 31 M user and 12 M kernel instructions for each walk, about 5 ms; `check` of `erp` is 308 G instructions, so 0.014% |
| The walk, syscalls | the same | 282 `getdents64`, 145 `openat`, 145 `fstat`, no `statx` for a file (`walkdir` reads the file type from the directory entry) |
| The reads and path lookups | `check src` of `medium` | 2.9% of the cycles: the kernel side of `read` 1.0%, `statx` 1.0%, `openat` 0.7%, `close` 0.2% (`perf record -g`, kernel frames) |
| All of the kernel | `check src` of `medium` | 8.8% of the cycles; the rest is page faults, `futex` and `madvise` |
| The same reads in the daemon | first `workspace_symbols` call through `oxabl mcp` on `medium` | 17,829 `openat`, 50,711 `statx`, 35,634 `read`, as `check` has (16,681, 49,701, 33,284) |

Both discovery and reads are under 5% of a run, so a parallel walk and an
asynchronous reader have nothing to win. A cold page cache (the pages of the
files dropped with `posix_fadvise`) makes the serial read of the 150 MB of
`erp/src` take 0.92 s instead of 0.08 to 0.10 s. `check` reads on all of its
threads, so it overlaps this wait.

The syscall count was higher than the file count, and it was not the walk: each root that used an include read it again, and asked `statx` for each include path before it. A run now keeps the text and the path answers of its includes (`CachedFileSystem`, `docs/design/shared-unit.md`, "One read of each file"). `check --json` of `erp` (14,380 files) went from 287,221 to 45,509 `openat` calls and from 870,175 to 70,836 `statx` calls, and its system CPU on one thread from 1.68 s to 0.48 s. A program is still looked up and read for its own analysis each time a stage asks. The share in the table above is from before this change.

Tossed, with the numbers (`read_probe`, a throwaway program that read the 14,380
files of `erp` three times, perf stat, three runs of each):

- Reading into a reusable 64 KiB buffer with no `statx` on the descriptor, then
  copying the bytes into a `Vec` of the right size. Kernel instructions fall
  5.5% (950 M to 900 M), because the `statx` is gone. User cycles rise from 71 M
  to 122 M, because of the extra copy, so the cycles of the two together are
  941 M and 957 M. No gain.
- `Vec::with_capacity(16 KiB)`, `read_to_end` and `shrink_to_fit`. User
  instructions rise from 73 M to 86 M, the total cycles do not change.
- Skipping the second `read` (the probe that returns 0 at the end of the file),
  which would make a short read the end of the file. That holds for a local
  file system and not for every network file system, and the failure is a
  silent cut of a source file. Not measured, because the risk is not worth one
  cheap `read` call.

What is left is the second path lookup of an include: `resolve_include` calls `exists` (one `statx` of the path), and the read opens the same path. A single "open, or not found" call would save that lookup. A run now makes it once for each include, not once for each use, so it is far too little to change the `FileSystem` trait and the observations that `ObservingFileSystem` records.

Before a timing of anything that opens files, compare `openat` and `openat2`.
On the machine of this measurement, `openat` took 4.6 to 6.9 µs and `openat2`
2.5 to 4.0 µs in a loop of 200,000 calls, and `perf record -g` of that loop
showed `perf_syscall_enter`, `trace_call_bpf_faultable` and `bpf_trace_printk`
under `openat`: a BPF program was hooked to the syscall. Time from such a
machine is not comparable with a clean one. The counts and the instructions
above do not depend on the hook.

## The scan for SHARED producers

A `DEFINE SHARED` consumer finds its `NEW SHARED` producer in a map of the
walk's files (`oxabl_index::producers`). `oxabl check`, `oxabl watch` and the
daemon's workspace pass build the map when the first file asks for a
producer (`DeferredProducers`), on the threads of `-j`. A file that asks
nothing does not wait for the map, and a walk with no `SHARED` consumer does
not scan. A file that asks waits until the map is complete, so no answer
comes from a part of the map. When the scan panics, the panic goes to the
file that ran it. Then every other question gets "not established" at once,
and nothing scans again.

The scan reads each file one time. A file that has no `{` and does not say
`NEW SHARED` or `NEW GLOBAL` is not parsed. Any other file is parsed at most
one time as written: a file that says the words, to find its own
definitions, and a file with a `{`, to know whether the index can read it
through its includes. Such a file is expanded one time. The names come from
a token scan of the two texts. Each `DEFINE` with `NEW` after it is parsed
alone, from its first token to the next `DEFINE`, where an `Eof` ends it. The
scan of the expanded text stops after the last `NEW SHARED` in it.

A statement that holds a `DEFINE` of its own (a `TRIGGERS` phrase) may not
parse alone. For the text as written, the names of the declare pass of the
whole parse then replace the names of the scan. For the expanded text, the
scan parses the whole text and does the same. When the whole text does not
parse, the index reads the text as written, and the names of the scan stay as
extra candidates. Otherwise there is no declare pass and no parse of the whole
expanded text.

The map can list a file that is not a producer: one whose expanded text does
not parse, or one whose `NEW SHARED` definition is in a later arm of an
`&IF` that the declare pass does not keep. The index of the consumer reads
the facts of each listed file and keeps only a file that defines the name,
so the answer does not change. `oxabl::pipeline::definitions_in` and
`SharedProducers::producers_of` give this superset to a library caller.

A lookup also asks the files that the run has indexed, because a lookup can reach a file that the walk does not list. The index keeps the files that define each name (`Memo::shared_definers`, filled where the facts are published), so a lookup reads only the definers of its name and not every indexed file. On a large real-world codebase kept outside the repository that removed 1.8% of the instructions of `oxabl check -j 1`. A test counts the files that one lookup reads (`SHARED_PRODUCER_READ` of `test_tally`).

`crates/oxabl/tests/cli_tests/check_producer_scan.rs` runs `oxabl check` over a tree
twice: with a file that asks for a producer, and with a file that does not.
The difference in parses is the parses of the scan, and the test wants one
for each file that needs it. A test build also counts the expansions of each
file of the scan (`oxabl_common::test_tally`, `OXABL_TEST_TALLY`), and the test
wants at most one. It fails when a walk with no consumer scans, and when a run
does not end in 60 seconds. A producer with a `TRIGGERS` phrase is the input
of that last test. The first check of `oxabl check --watch` (`watch_cli.rs`)
and the workspace pass of the daemon (`workspace_symbol_lsp.rs`) have the
same input and must end.

## Guards in test builds

A cost that came back is hard to see in a bench, so a test build of `oxabl`
counts it and a black-box test reads the count. A shipped build counts
nothing. Each test runs small inputs and wants a count that does not grow with
the work.

| Count | Where | Printed when | Test |
| --- | --- | --- | --- |
| line tables built (`SourceMap::built`) | `oxabl_common`, feature `test-panics` | `OXABL_TEST_SOURCE_MAPS` is set | `crates/oxabl/tests/cli_tests/check_source_maps.rs` |
| schema files parsed (`schema_file_parsed`) | `oxabl_common`, feature `test-panics` | `OXABL_TEST_SCHEMA_PARSES` is set | `crates/oxabl/tests/cli_tests/schema_cache.rs` |
| calls of `parse_program` (`parse_count`) | `oxabl_parser`, feature `test-counters` | `OXABL_TEST_PARSES` is set | `crates/oxabl/tests/cli_tests/check_producer_prefilter.rs`, `check_producer_scan.rs` |
| expansions of each file of the producer scan | `oxabl_common::test_tally`, feature `test-panics` | `OXABL_TEST_TALLY` is set | `crates/oxabl/tests/cli_tests/check_producer_scan.rs` |
| spellings of a path in the include findings of a root (`display_path::spell_from`) | `oxabl_common::test_tally`, feature `test-panics` | `OXABL_TEST_TALLY` is set | `crates/oxabl/tests/cli_tests/check_include_spelling.rs` |
| path resolutions of `canonical_path`, for the include findings of one root's unit (the daemon) and the labels of an include's diagnostics (the language server) | `oxabl_common::test_tally`, feature `test-panics` | the test calls `test_tally::within` | `crates/oxabl_daemon/tests/integration/context_canonical.rs`, `crates/oxabl_lsp/tests/integration/related_canonical.rs` |
| sites that a references request resolves in the unit that asks (`references.site_keys`, for each unit) | `oxabl_common::test_tally`, feature `test-panics`; the daemon writes it after the request | `OXABL_TEST_TALLY` is set | `crates/oxabl/tests/lsp_tests/references_lsp.rs` (`a_local_name_costs_no_resolution_of_class_calls`) |
| files each workspace pass of the daemon analyses | `oxabl_daemon`, through `oxabl_common`'s feature `test-panics` | `OXABL_TEST_PASS_COUNTS` is set | `crates/oxabl/tests/lsp_tests/incremental_pass_lsp.rs` |

`oxabl check --include-findings` spells each include file once for each worker, not once for each chain step of each expansion of each finding: `IncludeFiles` in `crates/oxabl/src/main.rs` keeps the text and the two spellings (relative and absolute root) of a file with one hash of its path. The rows share the spelling (`Arc<str>`), and the run filters the borrowed findings of the root instead of copying them. `oxabl_daemon::db::compute_context_diagnostics` resolves each distinct path once (`IsInclude`), and the language server's `Placer` resolves each label file once.

`check_producer_prefilter.rs` runs `oxabl check` over 3 and 6 roots of one
shape, with one `SHARED` consumer, and reads the parses of one more root. A
class root costs 1 parse (the lint of its expanded unit). A procedure root
with an include costs 2: the lint, and the producer scan, which must know if
the text as written parses. The producer scan reads a class or interface
header from the tokens (`oxabl_index::expansion_scan`). It cannot read more
from them: an include, a reference or a directive can mend a text that does
not parse as written, and the scan must then send the file to its expansion.

## The daemon after an edit

`scripts/bench/lsp-edit-pass.py` measures find references through `oxabl lsp`
on the `erp` workspace: the first request (with the cold workspace pass), a
second one, the first one after a one-character edit of another open file, and
one more. For each it prints the wall time, the CPU seconds of the daemon and
its peak RSS. Give it a short runtime directory of its own: the daemon socket
is in it.

```sh
scripts/bench/gen-workspace --preset erp target/ws-erp
cargo build --release -p oxabl
python3 -I scripts/bench/lsp-edit-pass.py target/release/oxabl target/ws-erp ~/rt-edit
```

By default the request asks for the references of the class `cls.pk3.C120`
(15 places), and the edit adds a character at the end of
`src/app/m47/p4716.p`, a program that two files run. The fourth argument names
another file to edit: `src/app/m0/p1.p` is a program that 570 files read
(through the includes that run it). Release build, 12 threads (`taskset -c
0-11`), on a machine with a load average of 16 to 25 from other work, so read
the CPU seconds before the wall times. "Before" is master with the lazy `SHARED`
producers and the schema cache; "after" is this change:

| Request | Before (a full pass after each edit) | After (`docs/design/workspace-pass.md`) |
| --- | --- | --- |
| First request (cold pass) | 8.6 s, 80.2 CPU s, 1,107 MiB | 8.6 s, 77.7 CPU s, 1,011 MiB |
| Second request, no edit | 0.29 s, 1.24 CPU s | 0.34 s, 1.24 CPU s |
| First request after an edit of `p4716.p` (the pass analyses 3 files) | 8.2 s, 80.4 CPU s, 1,263 MiB | 1.40 s, 2.5 CPU s, 1,011 MiB |
| First request after an edit of `p1.p` (the pass analyses 571 files) | 8.9 s, 81.0 CPU s, 1,247 MiB | 2.8 s, 15.5 CPU s, 1,225 MiB |

The cold pass keeps the lazy map of `SHARED` producers: it costs the same as
the cold pass of master. The pass of the `erp` workspace analyses 10,386 files.
The parts it keeps for the next pass take about 55 MB (`oxabl-test: workspace
pass ... kept`, in a test build), as many after an edit as after the cold
pass. While a pass that analysed files joins its parts, the daemon holds two
sets of parts, so the peak after the edit of `p1.p` is higher than before.

## `oxabl build` and the local cache

`docs/design/build-tool/hot-path.md` measures `oxabl build --plan` and a build
with the fake AVM on the `erp` workspace (no change, an edit of a leaf include,
an edit of an include that 5,037 units read) and splits a plan into its
phases. The local cache has a harness of its own: it stores, fetches and evicts
N sets in a new directory and prints the time of each step.

```sh
cargo run --release -p oxabl_build --example local_cache_harness -- target/cache-10k 10000
```

## JSON in the language server answers

`scripts/bench/lsp-json.py` asks `oxabl lsp` (or `oxabl mcp`) for one kind of large answer many times and prints the p50 wall time and the size of the answer. Kinds: `tokens` (semantic tokens of `src/app/m17/p1792.p`, 18,000 lines of the `erp` workspace, 281 KB), `symbols` (document symbols of the same file, 136 KB), `diagnostics` (open and close of a file with 5,000 `LINT0002` findings, 837 KB), `completion` (2 KB), `mcp` (`workspace_symbols`, 7 KB). Give it a short runtime directory of its own, like `lsp-edit-pass.py`. The `JSON_WAIT` variable pauses after the first answer, so a profiler can attach to the printed pids (the proxy and the daemon).

```sh
python3 -I scripts/bench/lsp-json.py target/release/oxabl target/ws-erp ~/rt-json tokens 100
```

Measured with `perf record --call-graph fp` on a release build with `-C force-frame-pointers=yes`, over both processes. The share is the self time of the `serde_json`, `serde` content buffer, `itoa` and `lsp_types` symbols:

| Answer | JSON share of the CPU, before | After |
| --- | --- | --- |
| tokens (281 KB) | 44% | 27% |
| symbols (136 KB) | 44% | not measured again |
| diagnostics (837 KB) | 40% | 22% |
| completion (2 KB) | 5.5% | 5.5% |
| `oxabl mcp` `workspace_symbols` (7 KB) | 0% | 0% |

Before, a large answer went through four JSON steps: the daemon built a `Value` and wrote it, the proxy of `oxabl lsp` read it into a `Value` again (the untagged `Message` of `lsp_server` buffers it a second time) and wrote it again for the editor. The proxy only forwards the frames of the daemon, so it now reads them as text (`transport::Inbound::Frames`, `forwarding_connection_over`) and writes them as they are. The two steps of the proxy were 28 to 33% of the CPU of a large answer.

Instructions and cycles of both processes for 100 requests (`perf stat -p`), and the p50 wall time (three alternating runs; a load average of 3 to 8 from other work, so read the instructions first):

| Answer | Instructions before / after | Cycles before / after | p50 before / after |
| --- | --- | --- | --- |
| tokens | 16.10 G / 10.92 G (-32%) | 10.89 G / 4.47 G | 25.4 / 18.4-20.1 ms |
| symbols | 4.65 G / 2.80 G (-40%) | 4.21 G / 1.35 G | 7.1 / 5.1 ms |
| diagnostics | 42.91 G / 27.86 G (-35%) | 36.95 G / 12.94 G | 27.1-28.5 / 21.5-23.4 ms |
| completion | 0.51 G / 0.49 G | 0.39 G / 0.39 G | 0.9 / 0.9 ms |

The cycles fall more than the instructions because the answer no longer waits on a chain of four threads that each touch every byte.

Measured, not worth it:

- `oxabl mcp` answers are text that the daemon bounds (`oxabl_daemon::tools::text`). The call took no JSON time in the profile. The analysis is the whole cost.
- A completion list is small. JSON is 5% of a 1 ms request.
- Building the `data` array of the semantic tokens by hand, with no `to_value` of the typed struct, saved nothing that a repeat of the run could tell from noise (11.1 G / 10.9 G / 11.2 G instructions against 10.8 G to 11.2 G). It was not kept.

Open: the daemon still builds a `serde_json::Value` for each answer and writes it (`Message` of `lsp_server` holds a `Value`): 27% of the CPU of the tokens answer and 22% of the diagnostics answer. A write straight from the typed struct needs a frame that is not a `Message` in the daemon's send path, and the in-memory connections of the tests would have to take it too.

## The build plan after an edit

`scripts/bench/build-plan.sh` measures `oxabl build --plan` on a generated
workspace with a settled store: a plan with no change (`noop`), a plan after a
comment line is added to `inc/hot/h0.i` (`hot-comment`, which the token hash
of the file keeps from analysing any includer, `docs/design/build-tool/store.md`,
"Token hashes"), and a plan after a statement is added to it (`hot-token`,
which analyses every includer). The workers are the fake AVM, and each binary
has its own copy of the workspace, because the hash of the executable is in
the analysis identity.

```sh
scripts/bench/build-plan.sh --preset erp --oxabl target/release/oxabl --runs 10
```

On `erp` (`inc/hot/h0.i` has 5,037 includers), 12 threads, a release build
with frame pointers, before and after the token hash:

| Plan | Before | After |
| --- | --- | --- |
| No change | 223.5 ms, 2.87 G instructions | 228.8 ms, 2.89 G instructions |
| A comment line in `h0.i` | 4.2 to 5.1 s, 196.8 G instructions | 254 ms, 3.07 G instructions |
| A statement in `h0.i` | 5.2 s, 196.9 G instructions | 5.2 s, 197.1 G instructions |
| No store (every file analysed) | 6.03 s, 255.2 G instructions | 6.21 s, 277.4 G instructions |

The plan with no store lexes each file once more for its token hash. The first
edit of a file after a change of the analysis identity (a new binary) still
analyses its includers, because its stored token hash was made under the old
identity.

## CodSpeed

The job `codspeed` uses the Simulation instrument: it runs each bench one time
under valgrind and counts instructions and cache misses. The result does not
depend on the load of the runner. The pull request comment shows each bench that
changed by more than the threshold.

- A new bench shows as "new". It has no result on the base to compare with.
- "Dominated by system calls" means that the bench reads files or a socket.
  Simulation does not count system calls, so the number is too low.
- A bench whose fixture changed is not comparable. Give a new input a new name.
- To find the cause of a change, open the flame graph of the bench on CodSpeed
  and compare it with the base.

The job `codspeed-memory` uses the Memory instrument (see [Memory](#memory)).

### Compare before the merge

CodSpeed runs on master, so it shows a slower benchmark after the merge. To see it before, count the same instructions on your machine:

```sh
python3 -I scripts/bench/instructions.py                              # the merge base with origin/master against the checkout
python3 -I scripts/bench/instructions.py --base <commit> oxabl_lint   # another base, and the benches of one crate
```

The script builds the benches of both sides, runs each one under callgrind and prints each benchmark that changed by 1% or more. It exits with 1 when a benchmark is slower by more than 5% (`--limit`) or is gone. The count does not depend on the load of the machine. The first run takes about four minutes on 24 cores; the counts of the base are kept, so the next one takes half of that. The benches of `oxabl_daemon` are not in the default list.

Run it for a change of the lexer, the parser, a rule, the effects, the navigation or the formatter. A benchmark that is slower because the code does more is a cost to name in the pull request. A benchmark that is slower for a file with nothing to report is a defect.

## Baseline

x86-64 Linux, rustc 1.100.0. The machine was loaded, so this table has no
times: read them on CodSpeed. The memory numbers are of the warm run, with the
names and the expressions of a program in its pools (`AstPools`).

| Bench | Allocations | Bytes requested | Peak |
| --- | --- | --- | --- |
| `check/file` | 9,976 | 9.6 MB | 3.8 MB |
| `check/workspace` | 247,975 | 182.2 MB | 1.5 MB |
| `check/workspace_include_findings` | 573,746 | 302.6 MB | 1.6 MB |
| `format/file_end_to_end` | 8,530 | 5.3 MB | 3.4 MB |
| `producers/scan` | 30,853 | 26.8 MB | 0.2 MB |
| `navigation/definitions` | 5,363 | 8.9 MB | 3.8 MB |
| `navigation/links` | 2,965 | 2.5 MB | 1.2 MB |
| `workspace_symbols/query` | 5,395 | 0.6 MB | 0.5 MB |
| `daemon_cycle/features_on_one_revision` | 17,093 | 16.0 MB | 1.5 MB |
| `lexer/large_mixed/lsp_bench` | 1 | 1.2 MB | 1.2 MB |
| `lexer/large_mixed/1mb` | 1 | 10.1 MB | 10.1 MB |
| `parser/large_mixed/lsp_bench` | 894 | 1.9 MB | 1.2 MB |
| `parser/large_mixed/1mb` | 12,031 | 16.8 MB | 10.7 MB |
| `semantic/large/lsp_bench/declare` | 140 | 0.19 MB | 0.11 MB |
| `semantic/large/lsp_bench/resolve` | 12 | 0.35 MB | 0.34 MB |
| `semantic/large/nested_blocks/declare` | 5,211 | 1.6 MB | 1.0 MB |
| `semantic/large/nested_blocks/resolve` | 14 | 1.8 MB | 1.7 MB |

`scripts/bench/cli.sh` on the same machine (`ci` workspace), from before the
pools. Wall time and RSS are rough:

| Surface | Wall | Peak RSS | Heap peak | Allocation calls | Instructions | `tokenize` | `parse_program` |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `check lsp_bench.p` | 0.04 s | 29 MB | 10.5 MB | 45,472 | 107.6 M | 36.6% (5 full + 167 small) | 25.2% (3 full) |
| `check big.p` | 7.76 s | 122 MB | 100.2 MB | 623,866 | 66,898 M | 0.6% (6 full + 159 small) | 0.3% (3 full) |
| `check src` (300 roots; callgrind with `-j 1`) | 0.14 s | 54 MB | 16.6 MB | 820,382 | 1,236 M | 34.4% (1,707 full) | 27.3% (1,107 full) |
| `check --include-findings src` (42,700 include findings) | 0.46 s | 87 MB | 36.1 MB | 6,344,394 | 15,479 M | 3.6% (1,707 full) | 3.0% (1,107 full) |
| `format --check src` (`-j 1` under callgrind) | 0.01 s | 30 MB | 4.0 MB | 160,963 | 362 M | 47.7% (900 full) | 16.4% (300 full) |
| `conformance -j 1 big.p` | 0.04 s | 53 MB | 41.1 MB | 74,854 | 160 M | 43.3% (1 full) | 46.2% (1 full) |
| `explain lsp_bench.p` | 0.01 s | 18 MB | 7.0 MB | 25,059 | 46.4 M | 17.0% (1 full) | 20.0% (1 full) |

The rows of this second table are also from before the formatter took the
tokens of its caller (`format_with_tokens`), and before `check` built each
file's line table once.
For this change alone, from commit `2285153` on the same machine and
toolchain: `check lsp_bench.p` goes from 103.6 M to 94.5 M instructions
(`tokenize`: 4 full calls, 0 small), and `format --check src` goes from 355.8 M
to 288.6 M (600 full calls instead of 900).

The test-only feature `test-counters` of `oxabl_lexer` counts the lexers and
the calls of `tokenize`. Cargo unifies a feature of a dev-dependency over a
workspace build, so a workspace-wide build, such as `cargo test --workspace` or
the CodSpeed CPU build, has it on. Its cost is up to three atomic additions
for each lexer, which is very small, and a build of the shipped binary does
not have it.

The test-only feature `test-counters` of `oxabl_parser` counts the calls of
`parse_program` and the bytes that their tokens cover. A test build of `oxabl`
prints the bytes lexed and parsed when `OXABL_TEST_LEX_PARSE` is set
(`crates/oxabl/tests/cli_tests/check_lex_parse_counts.rs`). As for the lexer, Cargo
unifies the feature of the dev-dependency over a workspace build, so the
CodSpeed CPU build has it on. Its cost is two relaxed atomic additions for each
`parse_program`, and a build of the shipped binary does not have it.
`docs/design/shared-unit.md` lists what each stage of `check` lexes and parses,
and the plan to do it once for each text.

The first slice of that plan (one `SharedFacts` for the indexes of the threads
of a walk, no lex of a format candidate that is the source, and no second lex
of the expanded text in the resolve pass), from commit `89ab4c3` on one
machine: `check lsp_bench.p` goes from 94.9 M to 80.2 M instructions, `check
big.p` from 1,191.6 M to 1,130.3 M, and `check -j 1 src` on the `ci` workspace
from 1,171.4 M to 1,077.9 M. On a real workspace of about 10,400 roots (16
threads), the CPU time goes from 183–186 s to 168–171 s and the peak RSS from
886–932 MB to 701–719 MB.

On the `erp` workspace (10,386 roots, 12 cores, a machine with other work on
it), the release binary of `oxabl check src` took 22.4 s and 237 CPU-seconds
(22.8 ms for each root), with a peak RSS of 719 MB. The system-allocator binary
had a heap peak of 317 MB and 244 million allocation calls.
`oxabl format --check src` took 2.0 s and 21 CPU-seconds, with a peak RSS of
574 MB, a heap peak of 138 MB and 28 million allocation calls. A real
workspace of 10,386 roots took 15.5 to 20 s on 16 threads, 182 to 192
CPU-seconds (17.5 to 19.5 ms for each root) and 828 to 843 MB of peak RSS.

The share of the instructions of `check -j 1` on the `medium` workspace
(callgrind, inclusive, so the shares overlap), and the share of the CPU time of
the real workspace (perf, inclusive):

| Stage | `medium` | Real workspace |
| --- | --- | --- |
| parse (`parse_program`) | 32.6% | 21.6% |
| tokenize | 25.0% | 16.6% |
| semantic (`analyze_file`) | 26.9% | 35% |
| of which `resolve_pass` | 20.2% | 26.6% |
| format channel | 13.6% | 5.9% |
| `BatchIndex::facts_for` | 6.7% | 9.6% |
| `SHARED` producers pre-pass | 6.8% | 16.8% |
| preprocessor (`process_inner`) | 3.8% | 9.1% |

The gaps between `erp` and the real workspace:

- The CPU time for each root is 25% higher, and the peak RSS 13% lower. The
  machine had other work on it during the run, so the CPU time is an upper
  bound.
- The lex and the parse have a larger share, and the semantic pass, the
  `SHARED` pre-pass and the preprocessor a smaller one. Fewer roots need the
  pre-pass: the `erp` roots that expand there are the classes with a directive
  and the launchers (about 19%), where 33% of the real roots expand. The roots
  that parse only after expansion cannot be generated, because `oxabl format`
  then reports the file as not formatted. The generated statements may also be
  simpler than real ones: this is not measured.
- The format channel has more than twice the share. The cause is not found.
- The real workspace has producers through an include, which the `erp`
  preset does not model.

The `medium` shares come from instruction counts of 1,040 roots and the real
ones from CPU time of 10,386, so a gap of a few points is not a finding.

`check big.p` spends 98% of its instructions in `SourceMap::new`, which
`LabelPlaces::rows` (`crates/oxabl/src/main.rs`) builds for each label of each
finding when the findings are reported (10,895 findings on `big.p`). This is a
regression, not an expected cost: the same run took 1,183 M instructions
before related locations were added to the findings. Issue #570 tracks it. The
in-process benches do not report findings, so only `cli.sh` shows it.

`check --include-findings src` has the same shape: 63% of its instructions are
in `SourceMap::new`, which `LabelPlaces::resolver` builds for each include
finding when it is reported. `check/workspace_include_findings` runs the fold
of the findings, not their report, so it does not show this cost.

### The global atom set on many threads

`string_cache` keeps every atom of more than seven bytes in one global set of
4,096 lists. A new atom (`OxablAtom::from`) takes the lock of one list and
walks it, and each entry is a cache miss. The atoms of the index stay alive
for the whole run, so on a large workspace each list holds many entries, and
the walk costs much more on 16 threads than one thread shows. Measure it at
the default `-j` with `perf`; `task-clock:u` works where the hardware events
do not:

```sh
perf record -e task-clock:u -F 199 -o check.data oxabl check src
perf report -i check.data --no-children --sort symbol --stdio | grep dynamic_set
```

The lexer interned the text of each string literal, date constant and include
reference, and each root lexed its includes again. Now the token keeps the
place of the text (`TokenValue::Text`). Release build, 16 threads, three runs
of `oxabl check` each:

| Workspace | `Set::insert` (perf, self) | User CPU | Wall |
| --- | --- | --- | --- |
| a large real-world codebase kept outside the repository | 3.03% to 1.94% | −2.0% | −1.5% |
| generated `erp` | 1.54% to 1.35% | 261.4 s to 259.8 s | 19.5 s to 19.4 s |

With `-j 1` under callgrind: `check big.p` 1,196 M to 1,176 M instructions (the older tables above predate
several changes and give other numbers for the same command),
`check lsp_bench.p` 94.7 M to 93.6 M, `check -j 1 src` of `ci` about 1%
fewer (1,166 M to 1,158 M in one build pair), `conformance -j 1 big.p` 160.0 M to 158.9 M.

The rest of `Set::insert` comes from the names that the semantic passes fold
and intern (`fold_atom`), and from `IndexName::new`. A cache of atoms in front
of the set, for each thread or for the process, did not lower the CPU: its own
lookup is a cache miss too, and the atoms it keeps make the lists longer.

### Folded names

The resolve and null passes look names up case-insensitively. They used to fold
each name for each lookup: `fold_atom` in `oxabl_semantic` (a stack copy, a hash,
a thread-local cache and an atom clone) and `lookup` in `oxabl_nulls` (a stack
copy and a hash of a `String`). `FoldedNames` (`oxabl_ast`) folds names into a
dense `FoldedNameId` backed by a sparse `NameId -> FoldedNameId` array. The
scope tree is keyed by the id and a lookup of a declared `NameId` is an array
index. The semantic table sits on the static table of the built-in handles
(`FoldedNames::with_base`), so it does not copy it.

In `oxabl_semantic`, the declare pass folds only declared identifiers on demand
(`FoldedNames::intern_pool_str`) instead of folding every string in `NamePool`
up front. Small tables (`<= 16` own names) scan linearly with a length and
first-byte check without allocating a hash table; larger pools start directly in
open-addressing mode sized once from the pool. Hashing uses an 8-byte SWAR
lowercase pass (including a branchless 4/2/1-byte SWAR tail) that also reports
whether the input was already lowercase, so `declare_pass` feeds already-folded
text straight into `atom_from_folded` without re-folding or UTF-8 validation.
The static system-handle base uses a 512-slot hash table (<10% load) plus a
length/letter pre-filter for linear mode, and `builtins::seed` copies no symbol:
the 49 system-handle symbols are one static set that every file shares, at the
ids below the base of its arena (`SymbolTable::seed_builtins`), so their read
and write counts are not kept. The resolve
pass uses a lazily allocated per-pass cache (`ResolveNameCache`) keyed by
`NameId` for undeclared pool lookups and folded atoms, bypassing allocation on
tiny pools (`<= 32` names).

Warm per-pass callgrind instruction counts (release build, `--zero-before` /
`--dump-after` on `declare_pass`, `resolve_pass`, `analyze_file`, and
`nulls_bench`), comparing `master` (`b89fe4b0`), the initial eager table
(`87b592b9`), and on-demand folding:

| Bench | `master` | Eager (`87b592b9`) | Lazy (current) | vs `master` |
| --- | ---: | ---: | ---: | ---: |
| `semantic/tiny/declare` | 10,632 | 19,362 | 7,691 | −27.7% |
| `semantic/medium/declare` | 16,918 | 23,348 | 16,256 | −3.9% |
| `semantic/skipped/declare` | 13,560 | 22,158 | 12,248 | −9.7% |
| `semantic/builtin_classes/declare` | 8,923 | 15,871 | 5,787 | −35.1% |
| `semantic/class_members/declare` | 46,539 | 59,366 | 47,986 | +3.1% |
| `semantic/class_members_indexed/declare` | 10,185 | 18,306 | 7,592 | −25.5% |
| `semantic/schema_heavy/declare` | 11,792 | 20,481 | 8,900 | −24.5% |
| `semantic/builtin_classes/analyze_file` | 67,563 | 83,076 | 68,636 | +1.6% |
| `semantic/skipped/resolve` | 34,194 | 21,184 | 22,022 | −35.6% |
| `semantic/large/lsp_bench/declare` | 576,535 | 625,069 | 527,075 | −8.6% |
| `semantic/large/lsp_bench/resolve` | 3,038,512 | 2,079,251 | 2,102,418 | −30.8% |
| `semantic/large/nested_blocks/declare` | 6,856,167 | 9,453,109 | 7,601,495 | +10.9% |
| `semantic/large/nested_blocks/resolve` | 13,786,362 | 9,820,117 | 9,991,460 | −27.5% |
| `nulls/wide_assign/unknown_in_comparison` | 40,633,845 | 32,397,876 | 32,515,452 | −20.0% |
| `nulls/branchy/unknown_in_comparison` | 139,586,464 | 106,257,612 | 107,090,026 | −23.3% |

On `nested_blocks`, all 4,001 names in the file are unique declared variables,
so lazy folding still interns every name (+745 K Ir in `declare`, down from
+2.60 M Ir eager), while `resolve` saves 3.79 M Ir (−14.7% across
`declare + resolve`). On `lsp_bench/declare`, allocations drop from 140 to 127
and peak memory from 107 KB to 103 KB. The atoms that remain are the ones that
the public API needs: a `Symbol` and a `Resolution` name a thing by
`OxablAtom`, and so do the schema and the class index. The global atom set is
still entered for each declared name and each miss, so this change does not
close the issue of the lock on many cores.

`oxabl_scope` is not on folded names. Its words come from tokens, not from the
pool, so each reference word would be interned once for each use (hash, probe
and compare) in place of a 32-byte inline copy. Measured on `hints/many_procedures`
that cost 48 M more instructions in `collect` and saved 16 M in `resolve`, a net
loss of 0.8%, so the words stay `Folded`. Making the resolve maps ids is the
change that would pay for the interning.
