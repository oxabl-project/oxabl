# Oxabl

Oxabl is a tooling suite for Progress ABL (OpenEdge 4GL), written in Rust: lexer, parser, semantic analysis, linter, formatter, language server, build tool and debug adapter. It is an unofficial project with no affiliation with Progress Software.

## Where to read

This file holds what most changes need. Read the guide of the area you change:

| Guide | Read it when you |
| --- | --- |
| `docs/agents/architecture.md` | change a crate: what it holds, its rules and the tests that guard them |
| `docs/agents/testing.md` | add or change tests: the test binaries, each suite and its test hooks, fuzzing, soak and mutation testing |
| `docs/agents/codegen.md` | change keywords, the VS Code grammar, snippets, handle or class tables, or the metaschema |
| `docs/agents/ci-and-release.md` | change CI, `xtask`, Windows support or the release workflow |
| `docs/agents/benchmarks.md` and `docs/performance.md` | add a hot path or claim a speed-up |
| `docs/design/*.md` | change a feature: each has its design of record |

Issues and PRDs are GitHub Issues (`docs/agents/issue-tracker.md`). A small fix done at once needs no issue.

Triage uses the labels `needs-triage`, `needs-info`, `ready-for-agent`, `ready-for-human` and `wontfix` (`docs/agents/triage-labels.md`). This is a single-context repository (`docs/agents/domain.md`).

## Code

Rust follows `docs/TIGER_STYLE.md`: safety first, then performance, then developer experience. Its lints come in with a ratchet, so an `#[allow]` added to pass one undoes the ratchet; fix the code instead.

Project helpers and tools are Rust (an `xtask` job or a crate subcommand), not shell scripts, unless they must run where no Rust tool exists (the install scripts).

The lexer classifies tokens so the parser dispatches on `Kind` variants, not on string comparisons. When the parser needs a new keyword, add it to `resources/keyword_overrides.toml` and regenerate rather than matching text with `eq_ignore_ascii_case()`. Hot paths (lexer, parser, per-token and per-file work) avoid heap allocation: removing one `to_lowercase()` per token once gave about 20% overall. `docs/agents/architecture.md`, "Lexer", has the detail.

Files with a "DO NOT EDIT" header are generated. Change their source and run `cargo run -p oxabl_codegen` (`docs/agents/codegen.md`); the CI job `Grammar drift` fails when a committed file differs from the generated one.

A lint rule that reports what OpenEdge does at run time rests on a program that OpenEdge 12.8.9 ran, and its test file says which rows it confirmed. A rule is silent for what it cannot see (an include that did not expand, a recovered parse, an unknown type). The `strict.access` rules DB011 to DB017 read the index facts of `oxabl_effects` (`IndexChoice`: the walked components with their direction, the fixed fields, the `BY` items, the negations); a negation (`NOT f`, `f <> c`) brackets no index. `find_not_unique::finds_one_record` says that a search finds at most one record, for DB005 and DB016; DB011 reads the `unique_match` fact that it is made of. Each new rule has the same entries as DB010, in number order: `rules/mod.rs`, `registry.rs`, the table in `lib.rs`, the registry test, `rules.md`, `docs/overview.md` and `docs/design/strict-analysis-plan.md`. The measurements behind the rules are in `docs/design/strict-analysis-open-questions.md` (sections 6.1, 8.11 to 8.18 and 11).

The refactorings (`oxabl_pipeline::refactor`, `docs/design/refactorings.md`) never change what a program does. Each rule is an allow-list: a form that it does not name is refused. A new allowed form has a test in `refactor_lsp` with the whole text after the edit, and each refusal has one beside a control.

Doc comments have one reader, `oxabl_apimodel::DocReader`, for `oxabl doc`, the editor and `deprecated-use` (`docs/design/doc-comments.md`). A comment is read on a request for one declaration, never for each file of a check, and the facts of a file keep none.

`oxabl db up` loads `.df` files only into databases that the same run made, and `oxabl db down` removes only what `up` made (`docs/design/build-tool/test-databases.md`, "Safety"). A change to either keeps every rule of that section.

## Build and test

```bash
cargo build -p <crate>
cargo test -p <crate> [-- <test name>]
cargo test -p <crate> --test integration <module>::   # one module of a crate's integration binary
cargo build --profile debugging                        # full debuginfo for a debugger
```

The `dev` profile keeps only line tables for workspace crates and no debuginfo for dependencies, so backtraces keep file and line but `target/` stays small. Use `--profile debugging` when a debugger needs variables and types.

Integration tests of most crates are modules of one test binary (`tests/integration/main.rs`, and in `crates/oxabl` one binary per area: `cli_tests`, `lsp_tests`, `build_tests`), because each binary costs a link and about 40 MB. Add a new test file as a `mod` there unless it needs a process of its own. `docs/agents/testing.md` has the rules and the suites.

Test builds understand `OXABL-TEST-HOLD`, `-PANIC`, `-COUNT`, `-LIMIT`, `-BOUND`, `-ABORT` and `-FAULT` markers in sources and paths. They let a test hold, break or count one step without sleeping; `docs/agents/testing.md` names each one. LSP tests need `TMPDIR` set to a short directory.

A test checks behaviour and never time: no test compares a measured time with a limit or with another time. Speed belongs to the benchmarks (`docs/performance.md`), a test that guards a cost counts the work, and a wait uses the `until` helper of its test tree (`docs/TIGER_STYLE.md`, "Behaviour, never time").

## Checks before a pull request

Run `cargo xtask ci --changed` and put its summary in your report. It runs the lint jobs and the tests of the area your branch changed; the heavy jobs (`musl-binary`, `vscode-e2e`, the Windows jobs) and the full suite run on CI, in the merge queue. On a shared machine set `CARGO_BUILD_JOBS=8`. To reproduce one CI failure, run that job: `cargo xtask ci <job>`.

After a rebase with a conflict, run `cargo xtask lost-content ORIG_HEAD HEAD` and name each conflicted file in the report.

An agent may open the pull request, wait for its checks and merge it, or queue it, when they are green. Releases are the person's: merging the Release Please pull request, tagging or publishing a version needs their word.

## Docs

Docs in this repository use simple technical English: short sentences, active voice, one term for one idea, the names the code uses. A prose paragraph is one line. Update the docs that describe a change in the same diff.
