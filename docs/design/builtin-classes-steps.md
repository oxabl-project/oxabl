# Built-in classes: implementation steps

The design is `docs/design/builtin-classes.md`. The data under it (the reflected catalog, the table and its one reader) is `docs/design/builtin-catalog.md`. Read both, and `docs/design/class-members.md`, first. This note replaces the steps of the first attempt (pull request #537). That attempt read the members from a crawl of the documentation. This one reads them from the table that the reflected catalog gives (#852). The feature code of #537 stays; its data layer does not.

The work starts from `master` on the local integration branch `feat/builtin-classes`. Each step is one task, in its own worktree and branch (`fanout/<task>`), merged into the integration branch with `git merge --no-ff`. The integration branch is pushed once, at the end.

## The order of the work

The data comes first (`builtin-catalog.md`, "Tests", and the tasks of #850, #851 and #852): one full crawl, the dump program and its import, the committed catalog, then the table and its reader, the cross-check and the version data. The steps below start when the table and its reader (`builtin_members.rs`) are on the integration branch. Steps 9 and 10 do not need them.

| Step | Task | Needs |
| --- | --- | --- |
| 0 | B4 | nothing |
| 1 | B11 | the table (B8), step 0 |
| 2 | B13 | step 1 |
| 3 | B14 | step 2 |
| 4 | B15 | step 2, the version data (B10) |
| 5 | B16 | step 3 |
| 6 | B17 | step 4 |
| 7 | B18 | step 3 |
| 8 | B12 | the table (B8) |
| 9 | B7 | the crawl (B1) |
| 10 | B5 | nothing |
| 11 | B19 | steps 4, 6, 8, and the answers on #854 |

`ABSTRACT` in type completion (item 4 of #688) is part of the table task (B8): `TypeSlot::New` reads `BuiltinClass::can_new()`.

## How the code of #537 comes over

The steps do not rebase #537. They take its code piece by piece, with `git show d2baac57:<path>` as the source, and fit each piece to the code of `master`. The reasons:

- About a third of the diff of #537 is its data layer (`builtin_normalise.rs`, `progress_builtin_overrides.toml`, the generated tables, the fail-closed rules for `EXTENT` and `MEMPTR`, "modes are not known"). The table of #852 replaces all of it.
- `master` has its own `surface.rs` (`ClassSource`, `class_surface`, `SurfaceMember`, `MemberOrigin`), made for completion. #537 adds a second API with the same names. The code of `master` has more consumers, so it stays.
- `master` is 116 commits ahead of the base of #537, with large changes in `resolve.rs`.
- The tests of the umbrella crate moved into `crates/oxabl/tests/{cli_tests,lsp_tests,build_tests}/main.rs`.

When a step takes a piece of #537, its commit message names the source commit. No commit message names a ticket key or an agent.

## The one reader

Every step reads the table through `oxabl_semantic::builtin::Catalog` (`builtin-data-layout.md`, "The reader"). The old text table and `builtin_members.rs` are gone (the readers moved in B8c). No step adds a second reader. The resolve pass reads it on the hot path:

- `Catalog::members_named(type, name)` is a binary search over the surface of the type, sorted by name id, and allocates nothing. `MemberView::params()` reads the parameters one at a time.
- `Catalog::surface(type)` and the shared tails give the whole built-in surface of a type. Completion, hover and `class_surface` read it, and filter it by role and access. The resolve pass does not: it looks up one name at a time.

## The rules of every step

- Compile, keep every test green, and run only the fast tier: `cargo xtask ci --changed` (with `CARGO_BUILD_JOBS=8`). Put its summary in the report. Never run the full suite.
- A test that pins the old boundary changes in the step that changes the behaviour, with its reason in the commit message. No other expectation changes. If one does, stop and report it.
- Each new test goes red when the code it guards is removed. The step report says which line was removed and which test went red, with the assertion it named.
- Each step updates the documents that describe what it changes.
- Step 1 creates every new built-in test file of the umbrella crate and its `mod` line. No later step edits `cli_tests/main.rs` or `lsp_tests/main.rs`. The workspace helper of the built-in tests is `crates/oxabl/tests/common/builtin_classes_ws.rs`.
- Measure the semantic benches of the step (see "Cost") with `valgrind --tool=callgrind` instruction counts when the machine is loaded, and put the numbers in the report.

## The facts that each step reads

| Fact of the table | Step that reads it, and how |
| --- | --- |
| A `BUFFER` parameter (no mode at runtime) | The reader gives `ParamMode::Input` and `Shape(Buffer)`, as for a workspace method. Step 3: a `Maybe` fit. Step 5: never a `No`. Steps 6 and 7: written `BUFFER name`, no mode word. |
| `Append`, `Bind`, `ByReference` | Steps 3 and 5 ignore them. Steps 6 and 7 write `APPEND`, `BIND` or `BY-REFERENCE` after the parameter. |
| A documentation-only row (`is_reflected()` false) | Step 2: the member resolves, its type is `Unknown`, and the level is not complete. Step 3: not a candidate. Step 5: no finding. Step 6: shown with the note "From the documentation only: oxabl has no runtime signature for it." Step 7: shown with no hint. |
| `since` | Completion: the version data task (B10). Step 5: `CL007` never reports the name. Steps 6 and 7: hidden when the project version is lower. All use `builtin_members::version_at_least`. |
| `access()`, `getter()`, `setter()` | Step 2: the access rules of `class-members.md`. Step 6: the access word. |
| `can_new()` | The table task (type completion); step 5 (`CL006` on a `NEW` of a type with `can_new` false is not judged: the compiler reports it). |

## Step 0. The design notes and the bench fixture

- `docs/design/builtin-classes.md`: the target design. It starts from the design of #537, rewritten for the table and its reader. It marks each part that is not built as planned.
- `docs/design/builtin-classes-steps.md`: this note.
- `crates/oxabl_semantic/benches/semantic_bench.rs`: the fixture and bench names `builtin_members` of #537 (`5ffe44bb`), unchanged: the source text is the const `BUILTIN_MEMBERS` in the bench file, and the group `semantic` runs it with the names `builtin_members/{declare,resolve,check,analyze_file}`. On `master` it measures the cost of today, so every later step compares against the same input. Do not change the fixture `builtin_classes`.

Verify: `cargo test -p oxabl_semantic --benches`. The base counts are in "Cost", "The base of step 0".

## Step 1. Built-in type symbols, sure answers and the lattice

Source in #537: `72f3ca7b`, the resolve part of `80c0c26e`, `fa6dc19b`.

- `crates/oxabl_semantic/src/resolve.rs`: `TypeLookup::Builtin` carries the row and `Option<SymbolId>` (the symbol is there when the answer is sure). Every place that matches `TypeLookup::Builtin` today gives `Resolved(sym)` and `Class(sym)` for a sure answer: `NEW`, `USING`, a dotted receiver, a type site, a type operand, `upgrade_class_decls` (also `CATCH`), `resolve_local_method_params`, the supertype edges of a local header, and the supertype loop of an indexed class. An answer that is not sure keeps `External`. The compiler order: a `Progress.*` candidate is the built-in type and the index is not asked; an `OpenEdge.*` or `Ccs.*` candidate asks the index first.
- One symbol for each built-in type that a file uses, memoized in `CrossFileState`. Its supertypes get no symbol: the lattice climbs `BuiltinClass::supertypes()`.
- `crates/oxabl_semantic/src/symbol.rs`: `record_builtin_type` and `builtin_type` stay; `builtin_class(sym)` gives the row of a built-in type symbol. `Symbol` stays 64 bytes.
- `crates/oxabl_semantic/src/coercion.rs`: every class symbol widens to `Progress.Lang.Object`; a built-in chain climbs the rows; a supertype outside the table gives `NotKnown`.
- `crates/oxabl_semantic/src/types.rs`: a built-in class is written with its documented name.
- `crates/oxabl_pipeline/src/navigate.rs`: `builtin_type_at` also finds a type that now resolves to a built-in symbol, so the type hierarchy and `oxabl/docEntry` answer as before.
- The test files: `crates/oxabl/tests/common/builtin_classes_ws.rs` (from `builtin_classes_ws/mod.rs` of #537), and the files `builtin_types_cli.rs`, `builtin_members_cli.rs`, `builtin_calls_cli.rs`, `builtin_members_lsp.rs`, `builtin_navigation_lsp.rs`, `signature_help_builtin_lsp.rs`, `builtin_sources_lsp.rs` with a module doc comment and their `mod` lines.
- Tests: `crates/oxabl_semantic/src/resolve_builtin_tests.rs` of #537 (sure and not sure, the collisions, the chain of `AppError`); `builtin_types_cli.rs` with the name cases of `builtin_classes_cli.rs` of #537 (`a_built_in_type_name_is_no_undefined_symbol`, `a_sure_built_in_name_is_typed_with_no_search_path`, `a_bare_name_that_an_unread_import_may_supply_is_not_typed`, `a_workspace_copy_of_an_openedge_class_wins`, `a_workspace_file_with_a_progress_name_does_not_replace_the_built_in_class`, `an_unnamed_package_class_wins_a_bare_name_unless_the_import_names_progress_lang`). The old-boundary tests: `crates/oxabl_lint/tests/integration/lint0001_class_names.rs` and `lint0004_cross_file_reasons.rs`, where a sure name is now resolved.
- `doc_entry_lsp.rs`, `hierarchy_lsp.rs` and `completion_handles_lsp.rs` stay green with no change.

Verify: `cargo xtask ci --changed`. Break the `Progress.Lang.Object` rule of `reaches` and see a test of `builtin_types_cli.rs` go red.

## Step 2. Built-in levels of a surface

Source: `5f92178a`, `fa6dc19b`, `d2baac57`.

- `crates/oxabl_semantic/src/resolve.rs`: `SupertypeLookup` gets `Builtin(&'static BuiltinClass)`, and `lookup_supertype_in` applies the compiler order of step 1. `walk_member_surface` reads a built-in level with `members_named` on the first lookup of a name, with no index. `lookup_inherited` mints the symbol with the type, the parameters with their modes and extents, the access, and `builtin_member(sym)`. Every class and interface reaches the members of `Progress.Lang.Object` (a lookup on a miss, not a level of every walk). A user `ENUM` gets `Progress.Lang.Enum` (`FLAGS`: `Progress.Lang.FlagsEnum`). The name rule of `method_set_open` for `Clone`, `Equals`, `GetClass` and `ToString` goes away. A class with no built-in ancestor other than `Progress.Lang.Object` does no other built-in work (`d2baac57`).
- Access is real. A `PROTECTED` built-in member is reached as `class-members.md` says for any member. The `LINT0001` softening for a class with a built-in ancestor goes away.
- A level with a documentation-only row, a generic level, and a supertype outside the table make the surface open, as in #537.
- `crates/oxabl_pipeline/src/fixtures.rs`: the parity rows of `b00844a7`.
- Tests: `builtin_members_cli.rs` (`built_in_member_types`, `built_in_member_types_with_no_search_path`, `a_user_class_that_inherits_a_built_in_class`, `a_class_that_inherits_a_built_in_class_types_its_own_calls`, `a_variable_of_an_interface_type_has_the_members_of_progress_lang_object`, `an_argument_of_a_built_in_call_is_used_and_read`, `signature_mismatch_reads_built_in_member_types`, `a_class_that_overrides_an_object_method_gives_no_finding_alone`), and new cases for what the table now gives: an `EXTENT` return into a scalar is `LINT0004` (`JsonObject:GetNames()`); an `EXTENT` property (`ICharacterArrayHolder:Value`); a `MEMPTR` argument to `ByteBucket:PutBytes`; a `PROTECTED` member through an instance; a member of a type that does not load has no type. `builtin_members_lsp.rs`: the published-diagnostics cases of `builtin_classes_lsp.rs`. The old-boundary cases of `class_members_cli.rs` as `5f92178a` changed them.

This step is the cost gate. If `builtin_classes/resolve` grows by more than the budget of "Cost", stop and report the callgrind numbers.

Verify: `cargo xtask ci --changed`; the parity legs. Remove the `Progress.Lang.Object` lookup and see `a_variable_of_an_interface_type_has_the_members_of_progress_lang_object` go red.

## Step 3. The pick with the modes of the table

Source: `586b6715`, the array part of `5073d152`.

- `crates/oxabl_semantic/src/overload.rs`: a built-in candidate has its modes, so it is a candidate like a workspace one (`modes_known` true). Keep the flag for the built-in functions. `never_converts` answers for two arrays what it answers for their elements. A fixed `EXTENT n` and an indeterminate `EXTENT` follow `class-members.md`. A documentation-only member is not a candidate.
- Tests (in `builtin_members_cli.rs`): the rows of the design table "Overloads"; two built-in candidates `INTEGER F(INPUT LONGCHAR)` and `DATE F(INPUT CHARACTER)` with a `CHARACTER` argument pick `DATE` (rule 3); an `OUTPUT` argument counts as a write (`LINT0002`, `LINT0006`).

Verify: `cargo xtask ci --changed`. Ignore the modes of a built-in candidate and see the rule-3 case go red.

## Step 4. One surface for every origin

Source: the `MemberDoc` part of `2cf4984e`; the rest of its `surface.rs` is dropped.

- `crates/oxabl_semantic/src/surface.rs`: `master`'s `class_surface` is the one API. Its walk uses the `SupertypeLookup::Builtin` of step 2. At a built-in supertype it adds the members of `builtin_surface(class, reach)` as `SurfaceMember`s with `MemberOrigin::Builtin(BuiltinMember)`, after the user levels. No `ClassSource` over the table: `ClassSource` does not change. `ClassSurface::complete` is true for a user class whose built-in ancestors are complete.
- `crates/oxabl_pipeline/src/completion/handles.rs`: a user class that inherits a built-in class lists the built-in members.
- `docs/design/completion.md` ("The class source", "Out of scope"), `AGENTS.md` (the `oxabl_semantic` line).
- Tests: `completion_members_lsp.rs`: the member list of a user class that inherits `Progress.Lang.AppError` is complete (`isIncomplete: false`) and lists `GetMessage`; a `PROTECTED` built-in member is listed inside a subclass and not through an instance. A unit test compares, for every reflected class and each role, the names `class_surface` gives with the names the resolve pass finds.

Verify: `cargo xtask ci --changed`. Stop at the built-in supertype and see the `isIncomplete` case go red.

## Step 5. `CL006` and `CL007`

Source: `7ece551f`, the rule parts of `5073d152`, the `proversion` plumbing of `fbf1f2f9` (`collect.rs`).

- `crates/oxabl_semantic/src/misfit.rs`, the lint rules `member_call_mismatch.rs` and `unknown_member.rs`, `registry.rs`, `rules/mod.rs`, `lib.rs` of `oxabl_lint`. Group `strict.calls`, preview, as `CL001` to `CL005`.
- Drop the fail-closed rules for a scalar that may be an `EXTENT` and for a `MEMPTR` against `OpenEdge.Core.Memptr`. Keep: a complete type only, a sure receiver only, no include or preprocessor argument that did not expand, `SUPER(...)` and `THIS-OBJECT(...)` not judged, no finding on a documentation-only row, `CL007` silent on a name that a `since` member has, and `CL007` and the count verdict of `CL006` silent when `proversion` is newer than the table version (`version_at_least`). Add a mode verdict: a constant given to an `OUTPUT` or `INPUT-OUTPUT` parameter is a `No`.
- `crates/oxabl/skill/references/rules.md`, `docs/overview.md`, `README.md`, the JSON schema when it lists rule codes.
- Tests: `builtin_calls_cli.rs` (`calls_that_no_overload_takes_and_unknown_members`, `the_member_rules_are_off_by_default`, `the_member_rules_need_no_search_path`, `a_super_receiver_is_not_judged_by_the_member_rules`, `a_newer_openedge_version_silences_the_absence_findings`, and the mode verdict), and the lint tests of `cl006_cl007_builtin_members.rs`.

Verify: `cargo xtask ci --changed`, `skill_rules`, `skill_drift`. Judge an incomplete type and see a silent case go red.

## Step 6. Hover, highlights and semantic tokens

Source: `eb9a16ca`, the hover parts of `5073d152`.

- `crates/oxabl_pipeline/src/navigate/hover/builtin.rs`, `navigate/hover.rs`, `navigate/semantic.rs`. The hover reads the overloads through `builtin_surface`. It writes the access word, the modes, the parameter flags and `EXTENT` from `BuiltinMember::signature()`. The sentence "Parameter modes are not known." goes away. A documentation-only row has its note; a `since` row is hidden below its version. The link is the page of the declaring type.
- Tests: `builtin_navigation_lsp.rs` with the hover, definition, references, highlight, semantic token and sweep cases of `builtin_classes_lsp.rs`, the hover strings changed for access and modes.

Verify: `cargo xtask ci --changed`.

## Step 7. Signature help and parameter-name hints (#853)

- `crates/oxabl_pipeline/src/navigate/signature.rs`: `builtin_class_sigs` and `builtin_constructor_sigs` read the row of each candidate (`builtin_member(sym)`), with modes known. A static call, `NEW` (the public constructors), and `SUPER(` in a class that inherits a built-in class. The label is `BuiltinMember::signature()`.
- `docs/design/signature-help.md`: the result; no seam is named any more.
- Tests: `signature_help_builtin_lsp.rs`, the cases of #853.

## Step 8. Go to super method of a built-in method (#826)

- `crates/oxabl_index/src/hierarchy.rs`: `builtin_may_declare` becomes `builtin_declares(type, method, params)`, which matches a method by name and by the parameter list (types, modes, extents; names do not count), and gives the declaring row. `super_methods` gives a match for a built-in method. The table task already changed `builtin_type` for the super-interfaces of an interface.
- `crates/oxabl_daemon/src/hierarchy/`, `crates/oxabl_lsp/src/hierarchy.rs`, `crates/oxabl_pipeline/src/navigate/doc_entry.rs`: the answer of `oxabl/superMethod` gets `builtins`: one entry for each built-in method, with the class, the kind, the member, the signature and the `oxabl/docEntry` JSON. A request without `"builtins": true` gets the same facts as gaps.
- `clients/vscode/src/superMethod.ts`, `superMethodModel.ts`: one built-in match and no location opens the documentation view at the member; locations and built-in matches open or peek the locations and offer "Open documentation".
- `docs/design/type-hierarchy.md`.
- Tests: the #826 criteria (`hierarchy_lsp.rs`, `superMethodModel.test.ts`, the `hierarchy` e2e scenario with the local documentation stub).

## Step 9. The block-header rule (#688 item 1)

- `crates/oxabl_pipeline/src/completion/context.rs` (`in_block_header`), `docs/design/handle-completion.md`. `DO WHILE QUERY q:|` lists the query members.
- Test: a case in `completion_handles_lsp.rs`.

## Step 10. Generator literals (#688 item 3)

- `crates/oxabl_codegen/src/handle_table.rs`: the bundle and the version come from the constants of `progress_docs.rs` and the index. The generated `handle_table.rs` does not change.
- Test: a codegen unit test that changes a constant and sees the header change.

## Step 11. Class sources from the OpenEdge installation (#854)

- A read-only class file for an `OpenEdge.*` or `Ccs.*` type found under `[workspace.sources].dlc` (or `OXABL_DLC_SOURCES`) at `<package path>.cls`. The sources ship inside the procedure libraries `$DLC/src/OpenEdge.Core.pl`, `OpenEdge.BusinessLogic.pl`, `OpenEdge.ServerAdmin.pl` and `netlib/OpenEdge.Net.pl`; the design gives the `prolib` extract commands, and the rule for the `\` names of `OpenEdge.BusinessLogic.pl`. Go to definition and peek of the type and its members, the locations of the type hierarchy and of go to super method, and the doc comment in the hover. The members still come from the table.
- A workspace class of the same name wins.
- Tests: `builtin_sources_lsp.rs` with a synthetic folder.

## Cost

Each step measures `tiny`, `medium`, `skipped`, `schema_heavy`, `class_members`, `class_members_indexed`, `builtin_classes` and `builtin_members` of `semantic_bench`, on the integration branch before the merge and on the step's branch. The budgets:

- `tiny`, `medium`, `skipped`, `schema_heavy`, `class_members`, `class_members_indexed`: no more than 1% more instructions.
- `builtin_classes/resolve`: no more than 30% over `master`. It does more work (it types what was `Unknown`).
- `builtin_members/*`: the number of step 0 is the base; the pull request states each step's number.

How the steps keep the cost low:

- A built-in supertype gets no symbol. The lattice climbs the rows of the table.
- A built-in level is read by name on the first lookup, with the binary search of `members_named`, which allocates nothing (`crates/oxabl_bench/tests/builtin_lookup_alloc.rs` guards it).
- `Progress.Lang.Object` is not a level of every walk: a miss looks up its members by name once.
- A class with no built-in ancestor skips the built-in work.

### The base of step 0

Instruction counts (`Ir`) on the integration branch at `fe354942` (the reflected-catalog table of #850 is in; the analysis code is `master`'s) plus the fixture, release bench profile. The count is the same on two runs.

| Bench | `Ir` |
| --- | --- |
| `builtin_members/resolve` | 196,889 |
| `builtin_members/analyze_file` | 317,979 |
| `builtin_classes/resolve` | 166,777 |
| `builtin_classes/analyze_file` | 267,033 |

The method: build the bench binary with `cargo bench -p oxabl_semantic --bench semantic_bench --no-run`. Run it once for each bench, in the harness's test mode (no `--bench` flag, so each function runs one time), under `valgrind --tool=callgrind --toggle-collect='*<fn>*'`, with `<fn>` = `resolve_pass` for `/resolve` and `analyze_file` for `/analyze_file`, and the argument `semantic/<fixture>/<bench> --exact`. The count holds one run of that function: for `/resolve` it is the resolve pass alone (the declare pass is in the setup). A later step uses the same command on its branch, and compares.

The pull request compares the CodSpeed runs of the base and of the branch, as `AGENTS.md`, "Benchmarks", says.
