# Fuzz targets

`cargo-fuzz` targets for the lexer, the preprocessor and parser, the lint
pipeline, the formatter, the `.df` formatter, the document outline and navigation (go to definition,
hover and document links), the reply parser of the AVM debug protocol, the framing of the debug adapter, the validation of the built-in class catalog blob, the codec of the workspace index store and the API model.
The crate is outside the workspace, so `cargo build --workspace` needs no
nightly toolchain. The CI job `Fuzz targets` formats and lints the crate on
stable, so the targets keep compiling; it does not run them.

The workflow `.github/workflows/fuzz.yml` runs them: every night at 03:17 UTC,
15 minutes per target, each target starting from the corpus the previous night
grew, plus the grammar fuzz of the VS Code client with a new seed. Any artifact
(a crash, a timeout, an out-of-memory input) fails the job and is uploaded as
`fuzz-findings-<target>`. A pull request that changes `fuzz/` or the workflow
runs it for 60 seconds per target; `workflow_dispatch` takes the seconds.

| Target | What it checks |
| --- | --- |
| `lex` | `tokenize` never panics, ends with one `Eof`, and its spans are ordered and on character boundaries. `TokenCache::tokenize` gives the same tokens when a region of the input (the first two bytes choose it) stands in its place, at the start of a text or between two other parts, and is met, kept and found. |
| `preprocess_parse` | The raw parse, and the parse of the preprocessed text, never panic. |
| `lint` | `LintPipeline::run` on one file (preprocess, parse, analyse, every rule) never panics, with the default rules and no schema, and with the strict rules and a schema. |
| `format` | `try_format_source` never panics, and formatting its own output changes nothing. |
| `df_format` | On a fuzzed `.df` text, `parse_df_tree` prints the text back byte for byte, `format_df` never panics, and when it formats, the loader reads the output as the same model (`oxabl_schema::test_support::model_text`, which lists every value and does not depend on the printer or on the guard of the formatter) with the same diagnostics (without their places) and formatting the output changes nothing (`docs/design/schema-edit.md`, "Format"). |
| `outline` | `outline` never panics, its spans and names obey the rules of `docs/design/document-outline.md`, and a second run gives the same outline. |
| `navigate` | On a fuzzed file, `.df` and include (`source \0 schema \0 include`) in a small workspace, go to definition, document highlights and hover at every offset and the document links never panic, every target is a file of the workspace, and every span is inside its file and on character boundaries. The schema browser's tree of the fuzzed `.df` holds the same tables and fields as the loader, both ways, with the `UPDATE`, `RENAME` and `DROP` directives of a delta file applied, also when an earlier file declares the tables it extends; every span of it is inside the file and on character boundaries; the language server's `byte_to_position` places every range where an independent count of lines and UTF-16 units does; and the tree serializes. The lossless tree of the fuzzed `.df` (`oxabl_schema::parse_df_tree`, `docs/design/schema-tree.md`) prints the text back byte for byte, and its model has the records of `parse_df`. The `.df` rules (`oxabl_pipeline::schema_lint::lint_df_text`, `docs/design/schema-rules.md`) run over the fuzzed `.df` with the `schema` group on, and every finding and loader diagnostic is in the root text, inside it and on character boundaries. `parse_display_format` and `parse_initial` read every field of the loaded schema. |
| `reply` | The frames of a stream never depend on where it is cut, a frame never holds a NUL, `parse_frame` never panics in either code page, and an error holds the text of the frame (`oxabl_debug`). A frame that parses is shown as the variables view of the debug adapter shows it: no panic, a value of at most 1001 characters, and no more references than the table holds (`oxabl_dap::vars`). |
| `dap` | The messages of a stream of the Debug Adapter Protocol never depend on where it is cut, a body is never over the limit, a body that is not a request is `Malformed` with a reason, and the arguments of a request read as each request type never panic, and an `evaluate` expression that passes is a reference with no blank, quote, parenthesis, operator or `;` (`oxabl_dap`), and the path map (`oxabl_dap::pathmap`) never panics on any roots, paths or output text, and the text of a condition, a hit count and a log message (`oxabl_dap::rules`) never panics and a rule that parses is decided with any values. The target never runs the adapter: a `launch` in the input would start a process. |
| `catalog` | `Catalog::decode` (`oxabl_semantic::builtin`) never panics on any bytes, for a blob as a cache file would be and for a valid blob with bytes changed (so the input gets past the header). A blob that decodes answers every read of the API without a panic, and the facts that the validation promises hold: a type is found by its name, a surface is in the order of the name ids and holds the rows of its names, a name is found in any case, and each direct supertype lists its subtype. The same bytes decode twice. |
| `index_store` | The codec of the workspace index store (`oxabl_daemon`, `docs/design/workspace-index-store.md`) never panics, on any bytes and on the same bytes after the magic value and the version. Bytes that decode are written again, and the written bytes read back as themselves. |
| `api_model` | The API model (`oxabl_apimodel`, `docs/design/api-model.md`) of a fuzzed text, read as a class file, a procedure and an include, with a second fuzzed include, a fuzzed `.handlers` file and a fuzzed `openedge.properties` (`source \0 include \0 handlers \0 properties`) and two route conventions: no unit has the parse state `failed` (a caught panic), every place is a line and column of the file that it names, the JSON is written, and a second build gives the same bytes. |

Each target runs its input with a stack of at least the analysis stack
(`oxabl_common::stack`, 64 MiB), as the CLI and the daemon do: on a smaller
stack, a nest that the parser accepts can overflow and show as a false crash.
`run.sh` raises `ulimit -s`, so the input runs directly on libFuzzer's thread. It also builds with debug assertions (`-a`), so a `debug_assert` in the parser or a pass is a finding.
With a smaller limit, for example a target started by hand, a worker thread on
the analysis stack runs it, at about 0.5 ms more per input (`src/lib.rs`).

```bash
cargo install --locked cargo-fuzz --root target/tools   # once, into the checkout
export PATH=$PWD/target/tools/bin:$PATH
fuzz/seed.sh                      # corpus: every ABL file and every .df file of the repository, plus deep and exponential shapes
fuzz/run.sh lint 600              # 10 minutes; limits: 2 GB RSS, 10 s per input, 64 KB inputs
cargo +nightly build --release --manifest-path fuzz/Cargo.toml --bin slowest
fuzz/target/release/slowest -n 10 fuzz/corpus/lint/*   # the slowest inputs of a corpus, per stage
```

Findings land in `fuzz/artifacts/<target>`; minimise one with
`cargo +nightly fuzz tmin <target> <file>`. `fuzz/findings/` keeps the minimised
inputs of the findings in the table below. `crates/oxabl/tests/cli_tests/format_stability.rs`
formats each input of `findings/format` twice through `oxabl format --stdout`
and fails when the second pass changes the output. `crates/oxabl_pipeline/tests/integration/navigate_findings.rs` replays each input of `findings/navigate` through the checks of the `navigate` target (highlights and definitions at every offset).

| Input | Target | Result |
| --- | --- | --- |
| `findings/parser/stack-overflow-nested-parens-6kb` | `lint`, `format`, `preprocess_parse` | Stack overflow in the expression parser. |
| `findings/parser/stack-overflow-18kb` | same | Stack overflow in the statement parser. |
| `findings/format/bare-cr-not-stable.abl` | `format` | The first format gives `"\r\n"`, the second `""`: the formatter kept a `\r` at the end of a line, and the line ending it wrote after it made a new `\r\n`. The formatter now reads a run of `\r` before a `\n` as part of the line ending, as the lexer reads `\r` as whitespace. |
| `findings/format/string-newline-lone-period.abl` | `format` | The first format indents the lone `.` by one space, the second removes it. The statement `F` starts on a line that begins inside the string, so that line keeps its bytes, but its continuation line moved as if the line moved to its depth. A continuation line now moves by nothing when the first line of its statement keeps its bytes. |
| `findings/format/unterminated-comment-double-cr.abl` | `format` | `/*` with no end, then `\r\r\n`: the lexer gives an invalid token to the end of the file, and the printer keeps one `\r` of the run and writes its own line ending, so each pass took one `\r` from the token. The guard compared invalid tokens (unterminated comments and strings) by kind only, so an unterminated string lost a `\r` the same way. It now compares their text, so the formatter bails. |
| `findings/format/unterminated-reference-cr-run.abl` | `format` | `{&d'` with no `}`, then a run of `\r` before a `\n`: the lexer gives one `Preprop` token to the end of the file. In a file whose lines mostly end in `\n` the printer took one `\r` of the run for the line ending it writes, so each pass cost the token a `\r`, and the guard compared `Preprop` by kind only, so it saw nothing (a changed `{&name}` was also invisible). The printer now keeps every `\r` of a line that ends inside a token unless the file's line ending is `\r\n`, which writes one itself. The guard compares a `Preprop` token by text, and without regard to case only when it is `{&name}` with nothing else inside (the keyword case style recases it). |
| `findings/format/kept-crlf-in-string-flips-ending.abl` (and `-246b`, `-then-lf-token-966b`: the two artifacts of the review, as the target reads them) | `format` | A string with a `\r\n` inside, then two line feeds. The printer kept the `\r\n` of the string, and the file's line ending counted it: the first pass dropped a blank line, so the second pass saw as many `\r\n` as `\n` and wrote `\r\n` for the whole file (or, with a bare `\n` inside another token, gave text that the formatter refuses). Only the line endings that the formatter writes now count (`ir::dominant_line_ending`, shared by the printer and the flush), so both passes choose the same ending. |
| `findings/format/property-stray-token-before-end.abl` | `format` | A `,` before the `END` of a property accessor: the line is covered by the property and by no body statement, but the accessor pass moved it with the body, so it moved again on each pass. Only a line whose indent came from the body's depth moves with the body now. A continuation line of a statement that starts on the head or colon line keeps its offset from that line. |
| `findings/daemon/stack-overflow-from-edits.cls` | `oxabl lsp` (see `scripts/soak`) | 416 `(` in a document kill the daemon. |
| `findings/daemon/macro-doubling-1gb.p` | `oxabl check` | 28 `&SCOPED-DEFINE` lines that double each other: 1.3 GB, and 3 GB at 30 lines. |
| `findings/outline/define-no-valid-symbol-6b` | `outline` | `&scop` plus a vertical tab: the `PreprocessorDefine` name is only whitespace, so `clean_name` gives `None` and the walker's `debug_assert` in `make` fires. |
| `findings/outline/name-outside-statement-24b` | `outline` | An untyped parameter list (`METHOD VOID Ru(n  ):`): the parser names the parameter `$0` with a span up to the next token, past the end of the parameter statement, and `named` asserts the name is inside the statement. |
| `findings/outline/parser-comment-tilde-2b` | `outline` (and any target built with debug assertions) | `~&`: a `Kind::Comment` token starts with `~`, and `classify_comment` in `oxabl_parser` asserts on it. Not in the outline code: the lexer left the token start on a stray `~`. The lexer keeps a stray `~` in the next token, on purpose: the formatter's guard compares token text, so it sees a lost tilde. `classify_comment` now skips leading tildes. |
| `findings/outline/parser-comment-tilde-blank-4b` | `outline` (and any target built with debug assertions) | `~ //`: the same assertion. The lexer also keeps the blanks after a stray `~` in the comment token. `classify_comment` now skips the blanks after a leading tilde too. |
| `findings/navigate/accumulate-name-no-span-39b` | `navigate` | `accum lv-count (average`: the parser read the lone name of an `ACCUMULATE` without the expression funnels that set a span, so the node kept the dummy span `0..0`. Document highlights then listed an empty span at the start of the file. The parser now gives the name its own span. |
| `findings/navigate/dynamic-new-class-no-span-27b` | `navigate` | `h=dynamic-new c ()`: the class operand of `DYNAMIC-NEW` is an inner node that no expression funnel stamps, so it kept the dummy span `0..0`, as the `ACCUMULATE` name above. The parser now gives it its own span, asserts at the end of a parse in a debug build that no expression keeps the dummy span, and `crates/oxabl_parser/tests/expression_spans.rs` checks the same over the repository's sources. |
