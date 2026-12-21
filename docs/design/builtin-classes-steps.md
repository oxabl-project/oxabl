# Built-in classes: implementation steps

The design is `docs/design/builtin-classes.md`. The data under it (the reflected catalog and the join) is `docs/design/builtin-catalog.md`. The table and its one reader are in `docs/design/builtin-data-layout.md`. Read both, and `docs/design/class-members.md`, first. This note replaces the steps of the first attempt (pull request #537). That attempt read the members from a crawl of the documentation. This one reads them from the table that the reflected catalog gives (#852). The feature code of #537 stays; its data layer does not.

The work starts from `master` on the local integration branch `feat/builtin-classes`. Each step is one task, in its own worktree and branch, merged into the integration branch with `git merge --no-ff`. The integration branch is pushed once, at the end.

## The order of the work

The data comes first (`builtin-catalog.md`, "Tests", and the tasks of #850, #851 and #852): one full crawl, the dump program and its import, the committed catalog, then the blob and its reader (`oxabl_semantic::builtin::Catalog`) and the join. The steps below start when the reader is on the integration branch. Steps 9 and 10 do not need it. There is no version filter, so there is no `since` column and no task for one.

| Step | Needs |
| --- | --- |
| 0 | the reader |
| 1 | step 0 |
| 2 | step 1 |
| 3 | step 2 |
| 4 | step 2 |
| 5 | step 3 |
| 6 | step 4 |
| 7 | step 3 |
| 8 | the reader |
| 9 | the crawl |
| 10 | nothing |
| 11 | steps 4, 6, 8, and the answers on #854 |
| 12 | steps 2 and 6 |
| 13 | every other step |

Step 12 is find references of built-in types and members, from the workspace (`builtin-data-layout.md`, "References"). Step 13 is the performance pass over the whole feature. It runs last, before the release, and brings every number of "Cost" inside its budget.

`ABSTRACT` in type completion (item 4 of #688) is part of the reader work: `TypeSlot::New` reads `TypeView::can_new()`.

## How the code of #537 comes over

The steps do not rebase #537. They take its code piece by piece, with `git show d2baac57:<path>` as the source, and fit each piece to the code of `master`. The reasons:

- About a third of the diff of #537 is its data layer (`builtin_normalise.rs`, `progress_builtin_overrides.toml`, the generated tables, the fail-closed rules for `EXTENT` and `MEMPTR`, "modes are not known"). The table of #852 replaces all of it.
- `master` has its own `surface.rs` (`ClassSource`, `class_surface`, `SurfaceMember`, `MemberOrigin`), made for completion. #537 adds a second API with the same names. The code of `master` has more consumers, so it stays.
- `master` is 116 commits ahead of the base of #537, with large changes in `resolve.rs`.
- The tests of the umbrella crate moved into `crates/oxabl/tests/{cli_tests,lsp_tests,build_tests}/main.rs`.

When a step takes a piece of #537, its commit message names the source commit. No commit message names a ticket key or an agent.

## The one reader

Every step reads the table through `oxabl_semantic::builtin::Catalog` (`builtin-data-layout.md`, "The reader"). The old text table and `builtin_members.rs` are gone (the readers moved to the catalog before step 0). No step adds a second reader. The resolve pass reads it on the hot path:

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
| `access()`, `getter()`, `setter()` | Step 2: the access rules of `class-members.md`. Step 6: the access word. |
| `can_new()` | The table task (type completion); step 5 (`CL006` on a `NEW` of a type with `can_new` false is not judged: the compiler reports it). |

## Step 0. The design notes and the bench fixture

- `docs/design/builtin-classes.md`: the target design. It starts from the design of #537, rewritten for the table and its reader. It marks each part that is not built as planned.
- `docs/design/builtin-classes-steps.md`: this note.
- `crates/oxabl_semantic/benches/semantic_bench.rs`: the fixture and bench names `builtin_members` of #537 (`5ffe44bb`), unchanged, and the twins `builtin_classes_twin` and `builtin_members_twin` (the same programs with each built-in type written as a workspace class of the package `twin`, which `TwinIndex` serves from the rows of the catalog): the source text is the const `BUILTIN_MEMBERS` in the bench file, and the group `semantic` runs it with the names `builtin_members/{declare,resolve,check,analyze_file}`. Every later step compares against the same input. Do not change the fixtures `builtin_classes` and `builtin_members`, and do not change the twin source rule (`twin_source`).

Verify: `cargo test -p oxabl_semantic --benches` (a twin whose members do not come from the index fails the setup). The base counts are in "Cost", "The base".

## Step 1. Built-in type symbols, sure answers and the lattice

Source in #537: `72f3ca7b`, the resolve part of `80c0c26e`, `fa6dc19b`.

- `crates/oxabl_semantic/src/resolve.rs`: `TypeLookup::Builtin` carries the row and `Option<SymbolId>` (the symbol is there when the answer is sure). Every place that matches `TypeLookup::Builtin` today gives `Resolved(sym)` and `Class(sym)` for a sure answer: `NEW`, `USING`, a dotted receiver, a type site, a type operand, `upgrade_class_decls` (also `CATCH`), `resolve_local_method_params`, the supertype edges of a local header, and the supertype loop of an indexed class. An answer that is not sure keeps `External`. The compiler order: a `Progress.*` candidate is the built-in type and the index is not asked; an `OpenEdge.*` or `Ccs.*` candidate asks the index first.
- One symbol for each built-in type that a file uses, memoized in `CrossFileState`. Its supertypes get no symbol: the lattice reads `TypeView::is_subtype_of` and the ancestors of the catalog.
- `crates/oxabl_semantic/src/symbol.rs`: `record_builtin_type` and `builtin_type` stay; `builtin_type(sym)` gives the `BuiltinTypeId` of a built-in type symbol. `Symbol` stays 64 bytes.
- `crates/oxabl_semantic/src/coercion.rs`: every class symbol widens to `Progress.Lang.Object`; a built-in chain climbs the rows; a supertype outside the table gives `NotKnown`.
- `crates/oxabl_semantic/src/types.rs`: a built-in class is written with its documented name.
- `crates/oxabl_pipeline/src/navigate.rs`: `builtin_type_at` also finds a type that now resolves to a built-in symbol, so the type hierarchy and `oxabl/docEntry` answer as before.
- The test files: `crates/oxabl/tests/common/builtin_classes_ws.rs` (from `builtin_classes_ws/mod.rs` of #537), and the files `builtin_types_cli.rs`, `builtin_members_cli.rs`, `builtin_calls_cli.rs`, `builtin_members_lsp.rs`, `builtin_navigation_lsp.rs`, `signature_help_builtin_lsp.rs`, `builtin_sources_lsp.rs` with a module doc comment and their `mod` lines.
- Tests: `crates/oxabl_semantic/src/resolve_builtin_tests.rs` of #537 (sure and not sure, the collisions, the chain of `AppError`); `builtin_types_cli.rs` with the name cases of `builtin_classes_cli.rs` of #537 (`a_built_in_type_name_is_no_undefined_symbol`, `a_sure_built_in_name_is_typed_with_no_search_path`, `a_bare_name_that_an_unread_import_may_supply_is_not_typed`, `a_workspace_copy_of_an_openedge_class_wins`, `a_workspace_file_with_a_progress_name_does_not_replace_the_built_in_class`, `an_unnamed_package_class_wins_a_bare_name_unless_the_import_names_progress_lang`). The old-boundary tests: `crates/oxabl_lint/tests/integration/lint0001_class_names.rs` and `lint0004_cross_file_reasons.rs`, where a sure name is now resolved.
- `doc_entry_lsp.rs`, `hierarchy_lsp.rs` and `completion_handles_lsp.rs` stay green with no change.

Verify: `cargo xtask ci --changed`. Break the `Progress.Lang.Object` rule of `reaches` and see a test of `builtin_types_cli.rs` go red.

## Step 2. Built-in levels of a surface

Source: `5f92178a`, `fa6dc19b`, `d2baac57`.

- `crates/oxabl_semantic/src/resolve.rs`: `SupertypeLookup` gets `Builtin(BuiltinTypeId)`, and `lookup_supertype_in` applies the compiler order of step 1. `walk_member_surface` reads a built-in level with `members_named` on the first lookup of a name, with no index. `lookup_inherited` mints the symbol with the type, the parameters with their modes and extents, the access, and `builtin_member(sym)`. Every class and interface reaches the members of `Progress.Lang.Object` (a lookup on a miss, not a level of every walk). A user `ENUM` gets `Progress.Lang.Enum` (`FLAGS`: `Progress.Lang.FlagsEnum`). The name rule of `method_set_open` for `Clone`, `Equals`, `GetClass` and `ToString` goes away. A class with no built-in ancestor other than `Progress.Lang.Object` does no other built-in work (`d2baac57`).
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

- `crates/oxabl_semantic/src/surface.rs`: `master`'s `class_surface` is the one API. Its walk uses the `SupertypeLookup::Builtin` of step 2. At a built-in supertype it adds the members of `Catalog::surface` and the tails as `SurfaceMember`s with `MemberOrigin::Builtin`, after the user levels. No `ClassSource` over the table: `ClassSource` does not change. `ClassSurface::complete` is true for a user class whose built-in ancestors are complete.
- `crates/oxabl_pipeline/src/completion/handles.rs`: a user class that inherits a built-in class lists the built-in members.
- `docs/design/completion.md` ("The class source", "Out of scope"), `AGENTS.md` (the `oxabl_semantic` line).
- Tests: `completion_members_lsp.rs`: the member list of a user class that inherits `Progress.Lang.AppError` is complete (`isIncomplete: false`) and lists `GetMessage`; a `PROTECTED` built-in member is listed inside a subclass and not through an instance. A unit test compares, for every reflected class and each role, the names `class_surface` gives with the names the resolve pass finds.

Verify: `cargo xtask ci --changed`. Stop at the built-in supertype and see the `isIncomplete` case go red.

## Step 5. `CL006` and `CL007`

Source: `7ece551f`, the rule parts of `5073d152`.

- `crates/oxabl_semantic/src/misfit.rs`, the lint rules `member_call_mismatch.rs` and `unknown_member.rs`, `registry.rs`, `rules/mod.rs`, `lib.rs` of `oxabl_lint`. Group `strict.calls`, preview, as `CL001` to `CL005`.
- Drop the fail-closed rules for a scalar that may be an `EXTENT` and for a `MEMPTR` against `OpenEdge.Core.Memptr`. Keep: a complete type only, a sure receiver only, no include or preprocessor argument that did not expand, `SUPER(...)` and `THIS-OBJECT(...)` not judged, no finding on a documentation-only row, and `CL007` and the count verdict of `CL006` silent for a type that is not `is_complete()`. Add a mode verdict: a constant given to an `OUTPUT` or `INPUT-OUTPUT` parameter is a `No`.
- `crates/oxabl/skill/references/rules.md`, `docs/overview.md`, `README.md`, the JSON schema when it lists rule codes.
- Tests: `builtin_calls_cli.rs` (`calls_that_no_overload_takes_and_unknown_members`, `the_member_rules_are_off_by_default`, `the_member_rules_need_no_search_path`, `a_super_receiver_is_not_judged_by_the_member_rules`, and the mode verdict), and the lint tests of `cl006_cl007_builtin_members.rs`.

Verify: `cargo xtask ci --changed`, `skill_rules`, `skill_drift`. Judge an incomplete type and see a silent case go red.

## Step 6. Hover, highlights and semantic tokens

Source: `eb9a16ca`, the hover parts of `5073d152`.

- `crates/oxabl_pipeline/src/navigate/hover/builtin.rs`, `navigate/hover.rs`, `navigate/semantic.rs`. The hover reads the overloads through `Catalog::surface`. It writes the access word, the modes, the parameter flags and `EXTENT` with `MemberView::write_signature`. The sentence "Parameter modes are not known." goes away. A documentation-only row has its note; the link is the page of the declaring type.
- Tests: `builtin_navigation_lsp.rs` with the hover, definition, references, highlight, semantic token and sweep cases of `builtin_classes_lsp.rs`, the hover strings changed for access and modes.

Verify: `cargo xtask ci --changed`.

## Step 7. Signature help and parameter-name hints (#853)

- `crates/oxabl_pipeline/src/navigate/signature.rs`: `builtin_class_sigs` and `builtin_constructor_sigs` read the row of each candidate (`builtin_member(sym)`), with modes known. A static call, `NEW` (the public constructors), and `SUPER(` in a class that inherits a built-in class. The label is `MemberView::write_signature`.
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

## Step 12. Find references of built-in names

- A built-in type or member is a referent by the id of its row. In a unit, a use is a site whose symbol has that id. A member is searched with its family: the rows of the same name that its type, the supertypes and the subtypes declare. The workspace pass keeps the built-in uses of each file, and a search reads the files of its ids. A built-in referent has no declaration in the workspace, so rename refuses it. A file with no built-in use costs nothing more. No file under the sources of the installation is searched. See `builtin-data-layout.md`, "References", and `references.md`, "Built-in names".
- Built in step 12. A call that resolves to a method of a workspace class that overrides a built-in method is a use of that method, not of the built-in one. A site that resolves to a built-in name is not a name that oxabl failed to resolve, so the references and the rename of a workspace method that has the name of a built-in member that the unit calls have no false gap.

## Step 13. The performance pass

- It runs last, before the release. It measures every fixture of "Cost" against its budget, and brings each number that is over inside it (the blob size, the gzip size of `oxabl_wasm`, and the resolve cost of the builtin fixtures if a step left one over).
- Step 13 has two parts: the resolve pass ("Step 13, the resolve pass: the numbers") and the catalog format ("Step 13, the catalog format: the numbers"). The state of each budget at the end is in "The final state of every budget".

## Cost

The budget applies to `semantic_bench` fixtures, measured on the integration branch just before a step and on the step's branch. A step states the number of each fixture it touches. Step 13 brings every number inside its budget before the release.

| Bench | Base | Budget |
| --- | --- | --- |
| `tiny`, `medium`, `skipped`, `schema_heavy` (resolve, analyze) | "The base" | Instructions within ±0.3%, allocations equal. No code path reaches the table: no `BuiltinRun` (a test counts it, step 1), and the type lookup is one binary search. |
| `class_members`, `class_members_indexed` (resolve, analyze) | "The base" | Instructions at most +0.5%, allocations equal. No tail is made, and a missed member name reads the `Object` tail only. With no index a miss still makes no walk. |
| `builtin_classes/resolve` | 119,472 | At most +10% (131,419), and at most `builtin_classes_twin/resolve`. |
| `builtin_classes/analyze_file` | 129,189 | At most +10% (142,107), and at most its twin. |
| `builtin_members/resolve` | 144,103 | At most +20% (172,923), and at most `builtin_members_twin/resolve`. The twin walks every member of its classes into a map first, so it costs more. |
| `builtin_members/analyze_file` | 176,379 | At most +20% (211,654), and at most its twin. |
| `builtin_catalog/members_named` (2,000 calls) | the first catalog bench | At most 300,000 instructions (150 for each call). |
| `builtin_catalog/type_named` | the first catalog bench | At most the cost of the text table's `builtin_class` on the same names. |
| `builtin_catalog/decode` | the first catalog bench | At most 3 M instructions. |
| Allocations of a catalog read | 0 | 0 (`crates/oxabl_bench/tests/builtin_catalog_alloc.rs`). |
| Allocations of the resolve pass of `tiny`, `medium`, `class_members` | 3, 4, 35 | Equal, within 0.5% (the same test). |
| Allocations of the resolve pass of `builtin_members` | after step 13 | 86 allocations and 22,832 bytes, ±0.5% (it was 138 and 27,972 after step 2, and 87 and 22,844 after the first performance pass). |
| `builtin_catalog.bin` | 693,652 bytes | At most 650 KB (`shipped.rs` holds the ceiling). Met after the catalog format: 540,720 bytes (540,732 after the fix of the `Object` rows). |
| `oxabl_wasm` raw | 7,849,702 bytes before the reader moved | At least 300 KB less. Met after the catalog format: 7,524,066 bytes. |
| `oxabl_wasm` gzip | 2,007,923 bytes before the reader moved | At most +50 KB. Missed after the catalog format: 2,075,197 bytes (+67,274). |
| `oxabl_semantic` build time | before the reader moved | Not more. |

How the steps keep the cost low:

- A built-in supertype gets no symbol. The lattice reads the ancestors of the catalog.
- A built-in level is read by name on the first lookup, with the binary search of `members_named`, which allocates nothing (`builtin_catalog_alloc.rs` guards it).
- The candidates of a member are rows in a few shared vectors of the symbol table (`InheritedSets`): a candidate has no entry in a hash table and no list of its own, and a receiver that is a class or an interface is read by name with no entry to prepare (`builtin-data-layout.md`, "The resolve pass").
- `Progress.Lang.Object` is not a level of every walk: a miss reads its tail once.
- A class with no built-in ancestor skips the built-in work.

### The base

Instruction counts (`Ir`) of one run of `resolve_pass` and of `analyze_file`, on the integration branch at `5745133d3` (the readers are on the catalog; the analysis code is that of the commit), release bench profile. The count is the same on two runs of each.

| Fixture | `/resolve` | `/analyze_file` |
| --- | ---: | ---: |
| `tiny` | 3,506 | 7,071 |
| `medium` | 8,683 | 25,901 |
| `skipped` | 19,209 | 44,114 |
| `schema_heavy` | 53,099 | none (the group has `declare` and `resolve`) |
| `class_members` | 64,183 | 141,887 |
| `class_members_indexed` | 104,517 | 131,613 |
| `builtin_classes` | 119,472 | 129,189 |
| `builtin_members` | 144,103 | 176,379 |
| `builtin_classes_twin` | 644,424 | 652,594 |
| `builtin_members_twin` | 882,105 | 936,288 |

The method: build the bench binary with `cargo bench -p oxabl_semantic --bench semantic_bench --no-run`. Run it once for each bench, in the harness's test mode (no `--bench` flag, so each function runs one time), under `valgrind --tool=callgrind --toggle-collect='*<fn>*'`, with `<fn>` = `resolve_pass` for `/resolve` and `analyze_file` for `/analyze_file`, and the argument `<group>/<fixture>/<bench> --exact` (the group is `semantic`, and `schema_resolve` for `schema_heavy`).

The setup of the benches that have an index (`class_members_indexed` and the twins) calls `analyze_file` once for each of them, whatever the filter says, so every run holds those calls. Run the same command with a filter that matches no bench (`semantic/none/x`) and subtract its count: it is 1,750,367 for `resolve_pass` and 1,901,292 for `analyze_file`. The twin index keeps its types in a `BTreeMap`, so that the count does not move between runs (a `HashMap` with a random seed moved it by about 1,000). A later step uses the same commands on its branch, and compares.

The pull request compares the CodSpeed runs of the base and of the branch, as `AGENTS.md`, "Benchmarks", says.

### The gate: the warm probe

The cold method above includes the setup of the bench and the first read of the catalog, so a small change in the atom table moves a no-built-in fixture by about 100 instructions. The gate of a step is the warm, isolated measure of the binary `semantic-probe` (`crates/oxabl_bench/src/bin/semantic_probe.rs`). It reads the fixtures and the indexes of `semantic_bench` from one shared file (`crates/oxabl_semantic/benches/semantic_fixtures/mod.rs`), so the two cannot drift. A test (`crates/oxabl_bench/tests/semantic_probe.rs`) fails when a fixture is dropped or renamed, when the bench and the probe stop sharing the file, and when the measure takes in more than the pass.

The probe runs one warm-up pass, and then one pass that it measures. It prints the allocations and the bytes of that pass. The pass runs inside `probe_resolve` or `probe_analyze_file`, so callgrind collects it alone:

```sh
cargo build --release -p oxabl_bench --bin semantic-probe
target/release/semantic-probe --list
target/release/semantic-probe class_members resolve
valgrind --tool=callgrind --toggle-collect='*probe_resolve*' \
  target/release/semantic-probe class_members resolve
```

The count of `Collected` in the output of callgrind is the number of instructions. Use `*probe_analyze_file*` and the argument `analyze_file` for `/analyze_file`. Build the probe on the base and on the branch, and compare the two counts and the two allocation counts. Every later step uses this method for its gate and states the cold method beside it. The count is the same on two runs.

The probe also measures the reads of the catalog: `semantic-probe --catalog <read>` makes 2,000 calls of one read (`members_named`, `type_named`, `member_name`, `type_ref` for the type of a member row, or `params` for each parameter of a member row) on the pairs of `builtin_catalog_bench`, inside `probe_catalog`, and prints the count of calls and the allocations. A warm-up outside that function makes the same calls first, so the cost of one call is the count of `Collected` with `--toggle-collect='*probe_catalog*'`, divided by the count of calls.

### Step 2: the numbers

Measured with the probe above (warm, isolated), base `8c8c33c7a` with the probe, against the branch of step 2. Instructions of one pass and allocations of one pass; the budget is the one of the table above.

| Fixture | `/resolve` base | `/resolve` step 2 | Change | `/analyze_file` base | `/analyze_file` step 2 | Change | Allocations (resolve) | Budget |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- | --- |
| `tiny` | 3,966 | 3,968 | +0.05% | 10,203 | 10,204 | +0.01% | 3, equal | ±0.3%: met |
| `medium` | 9,551 | 9,553 | +0.02% | 26,794 | 26,798 | +0.01% | 4, equal | ±0.3%: met |
| `skipped` | 23,098 | 23,133 | +0.15% | 41,395 | 41,389 | -0.01% | 8, equal | ±0.3%: met |
| `schema_heavy` | 57,721 | 57,723 | +0.00% | 88,718 | 88,749 | +0.03% | 12, equal | ±0.3%: met |
| `class_members` | 70,060 | 70,547 | +0.70% | 140,647 | 141,186 | +0.38% | 35, equal | +0.5%: resolve missed |
| `class_members_indexed` | 108,034 | 108,948 | +0.85% | 132,489 | 133,342 | +0.64% | 113, equal | +0.5%: missed |
| `builtin_classes` | 62,872 | 75,373 | +19.9% | 70,646 | 83,256 | +17.9% | 44 to 62 | +10%: missed |
| `builtin_members` | 90,022 | 179,345 | +99.2% | 117,016 | 231,636 | +98.0% | 55 to 138 | +20%: missed |
| `builtin_classes_twin` | 661,729 | 665,275 | +0.5% | 669,625 | 674,092 | +0.7% | 882, equal | no budget |
| `builtin_members_twin` | 904,568 | 936,041 | +3.5% | 955,947 | 987,073 | +3.3% | 1,080 to 1,088 | no budget |

Each `builtin_*` fixture is below its twin on both passes, as the budget wants. The count of a run varies by about 100 instructions with the heap layout of the process, so the probe runs every binary from one path. The cold method of "The base" gives for `builtin_classes` 63,323 to 72,729 and for `builtin_members` 88,646 to 173,653 (`/resolve`, the same machine); its noise is about 3,000 instructions between two runs of one binary, which is more than the budget of a no-built-in fixture, so it cannot gate one.

Where the cost goes. A member that is looked up mints one symbol for each candidate (`JsonObject:Add` has 17), and a symbol costs about 1.2 K instructions: its entry in the symbol arena, the side table of its row, the side table of its parameter list (a list of `CallParam`, with the types of the catalog read for each), and the link to the overload set. `builtin_members` mints 64 of them for 30 member names. A file with a built-in member also pays the first insert of each side table and a growth of the count table. The step does not mint fewer: the pick of step 3 reads each candidate, and hover and signature help (steps 6 and 7) read its row. The design that mints no symbol for a candidate (a range of rows that the pick reads in place) was the planned way to the budget of `builtin_members`. Step 13 measured it and did not build it: see "Step 13, the resolve pass: the numbers".

### Step 3: the numbers

Measured with the warm probe, every binary copied to one path, base `03f47bf80` against the branch of step 3. Instructions of one pass; the allocations are equal in every row.

| Fixture | `/resolve` base | `/resolve` step 3 | Change | `/analyze_file` base | `/analyze_file` step 3 | Change |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `tiny` | 3,968 | 3,968 | 0.00% | 10,204 | 10,204 | 0.00% |
| `medium` | 9,493 | 9,493 | 0.00% | 26,812 | 26,812 | 0.00% |
| `skipped` | 23,440 | 23,440 | 0.00% | 41,736 | 41,729 | -0.02% |
| `schema_heavy` | 57,352 | 57,352 | 0.00% | none | none | |
| `class_members` | 70,837 | 70,681 | -0.22% | 141,497 | 141,374 | -0.09% |
| `class_members_indexed` | 109,049 | 109,096 | +0.04% | 133,521 | 133,338 | -0.14% |
| `builtin_classes` | 75,201 | 75,201 | 0.00% | 83,062 | 83,062 | 0.00% |
| `builtin_members` | 179,128 | 179,108 | -0.01% | 231,645 | 231,519 | -0.05% |
| `builtin_classes_twin` | 666,501 | 666,427 | -0.01% | 675,346 | 675,282 | -0.01% |
| `builtin_members_twin` | 936,286 | 936,163 | -0.01% | 988,849 | 985,119 | -0.38% |

The step added no cost to a file with no built-in class (the largest change is `class_members` `/resolve` -0.22%, layout noise). The two misses of step 2 (`builtin_members`, `builtin_classes`) were not the subject of this step.

### Step 13, the resolve pass: the numbers

Measured with the warm probe above, on one path, base = `feat/builtin-classes` at `06bf9f2ed` (every step merged), now = this branch. The "before step 2" columns are the base of the table of step 2 above, which the budgets use. Instructions of one pass, and allocations of one pass.

| Fixture | `/resolve` before step 2 | `/resolve` base | `/resolve` now | Change from before step 2 | `/analyze_file` before step 2 | `/analyze_file` base | `/analyze_file` now | Change from before step 2 | Allocations (resolve) | Budget |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | --- | --- |
| `tiny` | 3,966 | 3,968 | 3,970 | +0.10% | 10,203 | 10,210 | 10,211 | +0.08% | 3, equal | ±0.3%: met |
| `medium` | 9,551 | 9,553 | 9,555 | +0.04% | 26,794 | 26,816 | 26,813 | +0.07% | 4, equal | ±0.3%: met |
| `skipped` | 23,098 | 23,126 | 23,108 | +0.04% | 41,395 | 41,412 | 41,425 | +0.07% | 8, equal | ±0.3%: met |
| `schema_heavy` | 57,721 | 57,723 | 57,724 | +0.01% | 88,718 | 88,757 | 88,850 | +0.15% | 12, equal | ±0.3%: met |
| `class_members` | 70,060 | 70,530 | 70,546 | +0.69% | 140,647 | 141,064 | 141,418 | +0.55% | 35, equal | +0.5%: missed by 0.19% and 0.05% (see the noise below) |
| `class_members_indexed` | 108,034 | 109,003 | 108,436 | +0.37% | 132,489 | 133,218 | 133,089 | +0.45% | 113 to 110 | +0.5%: met |
| `builtin_classes` | 62,872 | 75,385 | 72,681 | +15.6% | 70,646 | 83,278 | 80,733 | +14.3% | 62 to 56 | +10%: missed by 5.6% |
| `builtin_members` | 90,022 | 179,371 | 159,296 | +76.9% | 117,016 | 231,645 | 215,067 | +83.8% | 138 to 87 | +20%: missed by 56.9% |
| `builtin_classes_twin` | 661,729 | 665,206 | 667,188 | +0.8% | 669,625 | 673,966 | 675,876 | +0.9% | 882 to 881 | no budget |
| `builtin_members_twin` | 904,568 | 935,855 | 937,050 | +3.6% | 955,947 | 983,675 | 987,398 | +3.3% | 1,080 to 1,086 | no budget |

Each `builtin_*` fixture is below its twin on both passes. The resolve budget of `builtin_members` in `builtin_catalog_alloc.rs` is 87 allocations and 22,844 bytes now (it was 138 and 27,972).

**The noise.** The same source (the commit of the step 2 base with the probe) gives other counts when it is built again: in this session `medium` read 9,491 (9,551 in the table of step 2), `class_members` 70,464, `class_members_indexed` 108,195, `builtin_classes` 63,108 and `builtin_members` 90,247. The layout of the binary moves a count by up to 0.6%, which is more than the ±0.3% of a small fixture and about the +0.5% of `class_members`. Against that build, `class_members` is +0.12%, `class_members_indexed` +0.22%, `builtin_classes` +15.2% and `builtin_members` +76.5%. A budget of 0.5% or less on a fixture of 70,000 instructions needs the base built in the same session.

**What the change did.** The candidates of a member are rows in shared vectors of the symbol table, a parameter list is made in place, a class or an interface receiver is read by name with no entry to prepare, and the last built-in receiver is remembered. `builtin_members` went from 179,371 to 159,296 (-11.2%) and from 138 to 87 allocations; `builtin_classes` from 75,385 to 72,681 (-3.6%).

**What each lever gave, `builtin_members` `/resolve`.** The vectors and the parameter lists in place: 179,371 to 162,049. The read by name: 162,049 to 160,573. The last receiver, `method_set_open` for a built-in receiver and the inline extent wrapper: 160,573 to 158,854. The split of the function for the ratchet: 159,296.

**Where the cost is.** `builtin_members` `/resolve` costs 69,000 instructions more than before step 2 (callgrind, instructions of each function, before and after): the code of the resolve pass 33,400 (`mint_builtin_candidate` 6,800, `lookup_inherited` 5,700, `builtin_resolved` 2,900, `reachable_rows` 2,200, the entry of the name and the probe of a class with a built-in ancestor 3,000), the symbol table 5,900, the reader of the catalog 15,500 (`Catalog::type_ref` 6,000, `member_name` 3,700, `param` 2,700, `members_named` 2,000), the allocator and the hash tables 5,400, other 7,900. `Catalog::type_named` is 17,900 of the 159,000, and the same in the base. In `builtin_classes`, `type_named` is 22,000 of the 72,700.

The design that the budget of +20% needs does not pay as a design of symbols. The 66 candidates of the fixture cost about 470 instructions each: the symbol and its run take 140, the type of the return value 130 (`type_ref` and the symbol of a class type) and the parameters 200 (`Catalog::param` and the type of each). A candidate with no symbol saves the 140 only. Its type and its parameters are what the pick, hover, signature help and `CL006` read as `ResolvedType`s of this file, and a class type of a parameter is a symbol: reading them from the row when the pick needs them needs a symbol for each class type of each row in the set before the check pass runs (it holds no `&mut`), which is the scan of every parameter again. A list made for the call that needs it (the arity of the call) would leave the lists of the other overloads missing for signature help and for the count verdict of `CL006`. Neither is done. The remaining cost is in the reader of the catalog (`type_ref` 93 and `param` 68 instructions for each call, `type_named`, `member_name`), which the catalog format changed: see "Step 13, the catalog format: the numbers".

### Step 13, the catalog format: the numbers

The catalog format. Method. Instructions: callgrind (`--toggle-collect` on a `#[inline(never)]` function that makes the 2,000 calls of `builtin_catalog_bench`, same seed and pairs), in a probe crate outside the repository that links the base and the branch. The harness adds about 10 instructions to each call. Sizes: `wc -c` of the blob and of `target/wasm32-unknown-unknown/release/oxabl_wasm.wasm`, and `gzip -9 < file | wc -c`. Fixtures: the warm probe, base `32979f59b` (the branch of the resolve pass) against the branch of the catalog format.

| Goal | Budget | Before | After |
| --- | --- | --- | --- |
| Blob, raw | at most 650,000 | 693,652 | **540,720** (met) |
| `oxabl_wasm`, raw | at most 7,549,702 (300,000 under 7,849,702) | 7,666,865 | **7,524,066** (325,636 under: met) |
| `oxabl_wasm`, gzip | at most 2,057,923 (+50,000 over 2,007,923) | 2,128,092 | **2,075,197** (+67,274: missed by 17,274) |
| First read of `Catalog::shipped()` | cheap | 62,771 Ir | **7,801 Ir** |
| `type_named`, each call | at most 3,053 (the text table) | 6,846 | **1,279** (met) |
| `members_named`, each call | at most 150 | 164 | 219 (**missed**, worse by 55) |
| `Catalog::decode`, every check | at most 3,000,000 | 9,897,799 | 8,754,027 (missed before and after) |
| Allocations of a catalog read, of the resolve passes | 0, equal | 0, equal | 0, equal |

Warm probe, instructions of `resolve_pass` (the allocations did not move):

| Fixture | Base (the resolve pass) | After the catalog format |
| --- | ---: | ---: |
| `tiny` | 3,970 | 3,970 |
| `medium` | 9,555 | 9,555 |
| `skipped` | 23,378 | 23,397 (+0.08%) |
| `class_members` | 70,744 | 70,713 |
| `class_members_indexed` | 108,659 | 108,752 (+0.09%) |
| `schema_heavy` | 57,353 | 57,324 |
| `builtin_classes` | 72,819 | 55,840 (-23.3%) |
| `builtin_members` | 159,400 | 148,941 (-6.6%) |
| `builtin_classes_twin` | 665,614 | 702,736 (+5.6%) |
| `builtin_members_twin` | 936,892 | 977,319 (+4.3%) |

The twins read the catalog to make their index, so they cost more; they stay far over the fixtures that they twin. The levers, with the numbers of each, and the levers that are left, are in `builtin-data-layout.md`, "Cost", and "Size".

### Step 13, the second pass: the numbers

A second performance pass after the final review asked for the built-in code ten times faster. Measured with the warm probe, every binary from one path, base = `feat/builtin-classes` at `2309aebd3` with the catalog probe (no change of the analysis), now = the branch of the pass. Instructions of one pass; "without libc" leaves out the functions of the C library, as in the table below. The built-in work is the inclusive cost of the calls of the built-in functions (the catalog reads, `lookup_inherited` and the mint of the candidates, `probe_builtin_rows`, the type symbols, the overload pick, `BuiltinRun`, the uses of the file) that a function outside them makes.

| Fixture | `/resolve` base | `/resolve` now | `/analyze_file` base | `/analyze_file` now | Allocations (resolve, analyze) |
| --- | ---: | ---: | ---: | ---: | --- |
| `tiny` | 3,970 | 3,970 | 10,207 | 10,207 | 3, 10, equal |
| `medium` | 9,555 | 9,555 | 26,782 | 26,779 | 4, 17, equal |
| `skipped` | 23,116 | 23,276 (+0.69%; without libc 22,256, equal) | 41,405 | 41,565 (+0.39%; without libc equal) | 8, 15, equal |
| `schema_heavy` | 57,725 | 57,695 | 88,828 | 88,772 | 12, 23, equal |
| `class_members` | 70,254 | 70,243 | 141,289 | 140,439 (-0.60%) | 35, 116, equal |
| `class_members_indexed` | 108,155 | 108,343 (+0.17%; without libc equal) | 132,845 | 132,329 (-0.39%) | 110, 117, equal |
| `builtin_classes` | 56,293 | 50,685 (-10.0%) | 64,480 | 58,898 (-8.7%) | 56 to 55, 63 to 62 |
| `builtin_members` | 148,119 | 133,824 (-9.7%) | 204,166 | 183,301 (-10.2%) | 87 to 86, 116 to 110 |
| `builtin_members_indexed` (new) | 157,722 | 142,496 (-9.7%) | 213,728 | 192,208 (-10.1%) | 86 to 85, 115 to 109 |

The built-in work of `builtin_members` `/resolve` went from 72,442 to 57,978 instructions (-20%), and of `/analyze_file` from 102,518 to 81,510 (-20%); of `builtin_classes` from 18,603 to 13,049 (-30%) and from 21,342 to 15,808; of `builtin_members_indexed` from 78,587 to 62,996. Master (`34f568533`, the old text table, members with no type) costs 83,465 and 110,176 for `builtin_members` and 53,658 and 61,008 for `builtin_classes` in the same session. `oxabl_wasm` (built in the same session): 7,605,940 to 7,609,390 bytes, and 2,096,104 to 2,100,231 bytes gzip (+4,127, the code of the hash tables and of the decoded references). The total of `skipped` moves with the `malloc` of the glibc: the process makes the lookup tables of the catalog (about 45 KB) before the pass, and the heap of the pass is laid out another way. Its code is the same.

The reads of the catalog, with `semantic-probe --catalog` (instructions for each call, the harness included):

| Read | Base | Now |
| --- | ---: | ---: |
| `type_named` | 1,279 | 349 |
| `member_name` | 526 | 158 |
| `type_ref` (the type of a member row) | 99.7 | 41.0 |
| `params` (each parameter of a member row) | 288.5 | 165.3 |
| `members_named` | 218.7 | 220.8 |
| The first call of `Catalog::shipped()` | 7,801 | about 680,000 (it makes the lookup tables, once for the process) |

What each change gave is in the commit messages of the pass, and the method of each read in `builtin-data-layout.md`, "Cost". The changes: hash tables for the type names and the member names of the shipped catalog; typed slices for the columns that the reads use; the type references decoded once; the map of the built-in types of a file sized up front and kept in the symbol table (which also ends the scan of every symbol in `CL006` and in signature help); the overload pick reads its candidates in place and fits two primitives with no call; the family of a built-in member for find references reads only the related types (231 K to 14 K instructions for each family).

Why the built-in work is not ten times smaller. A built-in candidate is a symbol with its type and its parameter list, because the pick, hover, signature help, `CL006` and the references read candidates as symbols. `builtin_members` mints 66 of them for 12 names, at about 340 instructions each (22,400 of the 57,978). A candidate with no parameter list, read from its row when the pick needs it, was built and measured: the resolve pass of `builtin_members` cost 4,600 less, and `/analyze_file` 22,500 more, because the pick reads each candidate three times (the count, the modes and the fit) at each call. With the symbols as they are, the least work of the fixture is about 21,000 (one hash for each of 12 names, one `members_named` each, about 150 instructions for each candidate and about 500 for each of 6 type spellings), 2.8 times under the work now: a tenth of the base needs no symbol for a candidate and a pick that reads the rows in place, a change of the pick, hover, signature help, `CL006` and the references together.

### Step 13, the third pass (the redesign of the class resolution): the numbers

A third pass rebuilt the class resolution for the built-in classes. A candidate of a built-in member is a row of the catalog, not a symbol (`Overload::Row`, a `RowRef` of six bytes, see `builtin-data-layout.md`, "The resolve pass"); one view of an overload set (`SymbolTable::overloads`) serves the pick, hover, signature help, `CL006`, the static rule and find references; the pick is generic over the kind of its candidates and reads a set of rows in place, with a table of the primitive fits made when the crate is compiled; the members of a built-in receiver and of a class of the file with one built-in level are kept by ids, with no atom; the candidate spellings of a type name make no atom; the read and write counts are in the symbols, not in a hash map; and the built-in uses of a file are made when a reader asks for them. Measured with the warm probe, every binary from one path, in one session: master = `a4f91857` (the merge base, the old text table, members with no type), base = `feat/builtin-classes` at `f370c494` (after the second pass), now = the branch of the third pass. Instructions of one pass; in brackets, without the functions of the C library.

| Fixture | `/resolve` master | base | now | `/analyze_file` master | base | now | Allocations (resolve, analyze): base to now |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| `tiny` | 3,966 | 3,970 | 3,517 (3,391) | 10,014 | 10,207 | 9,754 (8,891) | 3 to 2, 10 to 9 |
| `medium` | 9,201 | 9,555 | 8,271 (7,795) | 26,396 | 26,779 | 25,495 (22,619) | 4 to 2, 17 to 15 |
| `skipped` | 23,036 | 23,276 | 21,665 (20,793) | 41,203 | 41,565 | 39,954 (38,171) | 8 to 6, 15 to 13 |
| `schema_heavy` | 57,358 | 57,695 | 51,815 (49,167) | 88,403 | 88,772 | 82,951 (78,923) | 12 to 8, 23 to 19 |
| `class_members` | 70,470 | 70,257 | 63,867 (59,549) | 140,369 | 140,460 | 133,903 (120,482) | 35 to 31, 116 to 112 |
| `class_members_indexed` | 107,677 | 108,347 | 100,649 (89,053) | 131,925 | 132,329 | 123,859 (111,215) | 110 to 106, 117 to 113 |
| `builtin_classes` | 53,667 | 50,685 | 37,446 (33,724) | 61,008 | 58,886 | 45,309 (40,987) | 55 to 33, 62 to 40 |
| `builtin_members` | 83,436 | 133,832 | 98,252 (90,143) | 110,073 | 183,329 | 144,717 (133,526) | 86 to 55, 110 to 79 |
| `builtin_members_indexed` | 95,720 | 142,508 | 110,101 (100,813) | 122,357 | 192,236 | 156,758 (144,196) | 85 to 62, 109 to 86 |
| `builtin_classes_twin` | n/a | 677,086 | 666,746 | n/a | 685,600 | 674,862 | 881 to 875 |
| `builtin_members_twin` | n/a | 935,838 | 916,234 | n/a | 982,807 | 961,143 | 1,086 to 1,074 |

Every fixture is cheaper than on the base, and every fixture but `builtin_members` and `builtin_members_indexed` is cheaper than on master (by 2.6% to 30%). `builtin_members` is +17.8% over master in `/resolve` and +31.5% in `/analyze_file` (+60.4% and +66.6% on the base): master gives its members no type and picks no overload. The built-in work of the resolve pass (the inclusive cost of the calls of the built-in functions that a function outside them makes, as the second pass measured it) went from 57,635 to 38,341 for `builtin_members`, from 63,304 to 43,836 for `builtin_members_indexed`, and from 11,807 to 8,763 for `builtin_classes`. `oxabl check` of the generated workspaces (`gen-workspace`, which writes no built-in type), whole process under callgrind: `ci` 703.1 M (master), 704.5 M (base), 700.4 M (now); `medium` 24.028 G, 24.034 G, 23.916 G. The commit messages of the pass give the numbers of each change.

### The final state of every budget

The last measure of each budget. The numbers are those of the final review of the milestone, which measured `master` (at `34f568533`) and the branch (at `c8d086634`) in one session with the warm probe under `valgrind --tool=callgrind` 3.27.1 (`--toggle-collect='*probe_<pass>*'`). They are against today's master, and so differ from the bases of the tables above, which were measured earlier. On master the `builtin_*` fixtures run on the old text table, which gives the members no type. "Without libc" leaves out the functions of the C library: the counts of the small fixtures move with the `malloc` of the glibc, not with the code of oxabl, so the counts without libc are the ones that a ±0.3% budget can judge.

| Budget | Final number | State |
| --- | --- | --- |
| `tiny`, `medium`, `skipped`, `schema_heavy`: ±0.3%, allocations equal | Resolve, total: +0.08%, +3.18%, +1.49%, -0.14%; without libc: +0.08%, +0.03%, +0.08%, +0.01%. `/analyze_file`, total: +1.96%, +1.65%, +0.93%, +0.04%; without libc: +0.08%, +0.08%, +0.11%, +0.16%. Allocations equal (3, 4, 8, 12 and 10, 17, 15, 23) | met in the code of oxabl; the totals move up to 3.18% with the `malloc` of the glibc |
| `class_members`: +0.5%, allocations equal | Resolve 70,762 to 71,095 (+0.47%, -0.25% without libc); `/analyze_file` 140,639 to 142,375 (+1.23%, -0.12% without libc); allocations 35 and 116, equal | met without libc; the total of `/analyze_file` is over |
| `class_members_indexed`: +0.5% | Resolve 107,481 to 108,660 (+1.10%, +0.55% without libc); `/analyze_file` 131,675 to 133,317 (+1.25%, +0.63% without libc); allocations 113 to 110 and 120 to 117 | **missed** by 0.05 and 0.13 points without libc |
| `builtin_classes`: +10%, and at most its twin | Resolve 53,665 to 55,417 (+3.3%); `/analyze_file` 61,029 to 63,502 (+4.1%); allocations 31 to 56 and 38 to 63; the twin costs 701,249. After the second pass, in its own session: master 53,658 and 61,008, the branch 50,685 and 58,898 (-5.5% and -3.5%) | met |
| `builtin_members`: +20%, and at most its twin | Resolve 83,501 to 148,325 (+77.6%); `/analyze_file` 110,151 to 204,307 (+85.5%); allocations 47 to 87 and 71 to 116; the twin costs 972,599 and 1,021,371. After the second pass, in its own session: master 83,465 and 110,176, the branch 133,824 and 183,301 (+60.3% and +66.4%), allocations 86 and 110 | **missed** by 40.3 and 46.4 points; at most its twin: met |
| Allocations of the resolve pass of `builtin_members` | 86 allocations, 22,832 bytes (was 138 and 27,972 after step 2, and 87 and 22,844 after the first pass) | met (the budget is the set number, ±0.5%) |
| `builtin_catalog/members_named`: 150 Ir for each call | 221 (`semantic-probe --catalog`, the harness included) | **missed** |
| `builtin_catalog/type_named`: at most 3,053 | 349 after the second pass (1,279 before it) | met |
| `builtin_catalog/decode`: at most 3 M | 8,754,027 | **missed** (no hot path runs it) |
| Allocations of a catalog read: 0 | 0 | met |
| `builtin_catalog.bin`: at most 650 KB | 540,732 bytes | met |
| `oxabl_wasm` raw: at least 300 KB under | 310,961 under the module of master (7,605,936 against 7,916,897); 307,507 under after the second pass (7,609,390) | met |
| `oxabl_wasm` gzip: at most +50 KB | +70,611 over the module of master (2,096,685 against 2,026,074), measured by the `wasm` job; +74,157 after the second pass (2,100,231) | **missed** by 24,157; `crates/oxabl_wasm/size-budget-gzip.txt` makes the job fail on growth |
| `oxabl_semantic` build time: not more | measured at step 0 only (4,418 ms and 4,341 ms against 4,471 ms and 4,409 ms before; `handle-completion.md`), not again | not established for the final state |

The rows of `builtin_*` and `class_members*` are the numbers before the fix of the `Object` rows (a type with a member of the name of a `Progress.Lang.Object` member keeps the rows that the member does not override, `builtin-data-layout.md`, "Surfaces"). The fix adds 7 entries to the surfaces of the blob. Its effect, in a session of its own on the same branch before and after (the counts of this session are within 0.2% of the review's, so the numbers are not mixed with the table): `builtin_classes` resolve 55,527 to 56,274 (+1.3%) and `/analyze_file` 63,632 to 64,443 (+1.3%), the bytes of the pass +4; `builtin_members` 148,106 to 148,116 and 204,155 to 204,175; `class_members` 70,209 to 70,258 (+0.07%) and 141,291 to 141,297; `class_members_indexed` 108,162 to 108,162 and 132,833 to 132,849 (+0.01%). The allocations did not change. The extra cost of `builtin_classes` is one more candidate: the call `Progress.Lang.Class:GetClass(...)` now finds the instance `GetClass()` of `Progress.Lang.Object` beside the static overload.

The `oxabl_wasm` sizes at the merge with master `0feab92b2` are in `builtin-data-layout.md`, "Cost": raw 304,062 bytes under master (met), gzip 82,525 bytes over it (**missed** by 32,525).

The misses and what each lever that is left would give are in `builtin-data-layout.md`, "Cost". Two of them are decisions for the maintainer: the gzip budget of `oxabl_wasm` (the surface as the walk of the levels would meet it and costs about 467 instructions for each `members_named` call), and the resolve cost of `builtin_members` (the remaining cost is the decode of the types of the candidates: no symbol for a candidate would save 4%).
