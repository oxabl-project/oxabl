# Changelog

## [6.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v5.0.0...oxabl_common-v6.0.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003)) ([403c6b6](https://github.com/oxabl-project/oxabl/commit/403c6b6ead0231c4a55a595fe6fc78bfa6d683bc))
* **lint:** classify sensitive database fields, and report where they leave the program ([#974](https://github.com/oxabl-project/oxabl/issues/974)) ([411eafc](https://github.com/oxabl-project/oxabl/commit/411eafc5d003dea6cf01a6b4968453fd18f2c97d))
* **lint:** flow rules, hints on findings, and exact counts on routine lenses ([#972](https://github.com/oxabl-project/oxabl/issues/972)) ([23b218c](https://github.com/oxabl-project/oxabl/commit/23b218c792e0022516747bbd0b97b9a8236e3313))
* **lint:** report unsafe database writes and broken class contracts ([#971](https://github.com/oxabl-project/oxabl/issues/971)) ([09121a3](https://github.com/oxabl-project/oxabl/commit/09121a352e32ee53519985529f59b921a7b06c8b))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988)) ([2787899](https://github.com/oxabl-project/oxabl/commit/278789937c7b20ed893b118526b6d8ae36a690de))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997)) ([a01e209](https://github.com/oxabl-project/oxabl/commit/a01e209baafbe64448ea85a0eeb08f6da97728f6))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945)) ([0feab92](https://github.com/oxabl-project/oxabl/commit/0feab92b20d63c7e3a3923eae0a7703243408fae))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))


### Bug Fixes

* **build:** give each cache store its own directory on Windows, and make load-dependent tests wait for events ([#958](https://github.com/oxabl-project/oxabl/issues/958)) ([e047c99](https://github.com/oxabl-project/oxabl/commit/e047c99fb9e19a0a89bc15019b27bca622ae0e6b))
* **build:** say why a compile key changed, and keep the logs of a running view ([#952](https://github.com/oxabl-project/oxabl/issues/952)) ([f882794](https://github.com/oxabl-project/oxabl/commit/f88279427b1f70abf0b8aa93c0cc770fdc9d94de))
* **daemon:** keep one daemon after an update, and keep its exit reason ([#962](https://github.com/oxabl-project/oxabl/issues/962)) ([0016b01](https://github.com/oxabl-project/oxabl/commit/0016b01643325de45c3762368100c9055204cf9d))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))
* take back the slowdown of the new rules, and compare benchmarks before a merge ([#978](https://github.com/oxabl-project/oxabl/issues/978)) ([d0a88c9](https://github.com/oxabl-project/oxabl/commit/d0a88c9879666405e983a37869e30c407bf1503e))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v4.0.1...oxabl_common-v5.0.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.

### Features

* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))

## [4.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v4.0.0...oxabl_common-v4.0.1) (2026-12-06)


### Bug Fixes

* **lint:** keep LINT0002 and LINT0006 silent for a name that a skipped &IF branch reads ([#564](https://github.com/oxabl-project/oxabl/issues/564)) ([#886](https://github.com/oxabl-project/oxabl/issues/886)) ([c218a45](https://github.com/oxabl-project/oxabl/commit/c218a458e634e6b1e43e8a1ae23aae8585f7a698))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1

## [4.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v3.0.0...oxabl_common-v4.0.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v2.0.0...oxabl_common-v3.0.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** source actions to fix keyword case and expand abbreviations ([#690](https://github.com/oxabl-project/oxabl/issues/690)) ([55e75ca](https://github.com/oxabl-project/oxabl/commit/55e75cadc42fdb34008fc268f4f481a462a5b31d))
* **mcp:** an MCP server over the daemon for coding agents ([#683](https://github.com/oxabl-project/oxabl/issues/683)) ([09d5165](https://github.com/oxabl-project/oxabl/commit/09d5165443dbb0b5c87ba8556ca4d0b06c91ed3b))
* **release:** a Windows x86_64 binary and a PowerShell installer ([#689](https://github.com/oxabl-project/oxabl/issues/689)) ([b52fbc6](https://github.com/oxabl-project/oxabl/commit/b52fbc69778f66cf7ac841c1e39563f47f7bb3b8))
* **tools:** let agents build and read compile views ([#720](https://github.com/oxabl-project/oxabl/issues/720)) ([7264dab](https://github.com/oxabl-project/oxabl/commit/7264daba07b20037a50b65ca3d58d87a43f57e13))
* **vscode:** highlight the read-only side of a diff ([#725](https://github.com/oxabl-project/oxabl/issues/725)) ([e3d91bf](https://github.com/oxabl-project/oxabl/commit/e3d91bf70555e7875062127c65c0bb4f53b17ff4))


### Bug Fixes

* **lsp:** bound the wait for the daemon's initialize answer ([#661](https://github.com/oxabl-project/oxabl/issues/661)) ([fee5462](https://github.com/oxabl-project/oxabl/commit/fee5462fbdb0f5e9598b3c9b7a34d5edc6b1ebb9))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Performance Improvements

* **check:** lex and parse an unexpanded root once for the format check and the analysis ([#648](https://github.com/oxabl-project/oxabl/issues/648)) ([d9981f8](https://github.com/oxabl-project/oxabl/commit/d9981f8b7112cac7becd879647466617f37156d6))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0

## [2.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.6.0...oxabl_common-v2.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))
* **daemon:** keep the subtype index and build it in the background after the first request ([#622](https://github.com/oxabl-project/oxabl/issues/622)) ([57c62aa](https://github.com/oxabl-project/oxabl/commit/57c62aa199dc7781021a9d279fb60bd9102c182d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 7.0.0 to 8.0.0

## [1.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.5.0...oxabl_common-v1.6.0) (2026-11-27)


### Features

* **lsp:** declarations from include files in the outline ([#543](https://github.com/oxabl-project/oxabl/issues/543)) ([6cb14cf](https://github.com/oxabl-project/oxabl/commit/6cb14cfa78751724c799ff61bed2a01579e0e285))
* **lsp:** go to implementation, super method and type hierarchy ([#531](https://github.com/oxabl-project/oxabl/issues/531)) ([578188c](https://github.com/oxabl-project/oxabl/commit/578188ca8f9ce6c59561500e67bddf0964838b13))
* **lsp:** reference-count code lenses ([#532](https://github.com/oxabl-project/oxabl/issues/532)) ([1af858b](https://github.com/oxabl-project/oxabl/commit/1af858b6fdaa262d205abe24d5e34a24b1491ed9))
* **lsp:** signature help and parameter-name inlay hints ([#533](https://github.com/oxabl-project/oxabl/issues/533)) ([eaeab6b](https://github.com/oxabl-project/oxabl/commit/eaeab6be41c16d152b1b3042b34d4244580d8046))


### Bug Fixes

* **lsp:** the proxy and the daemon never wait on each other ([#578](https://github.com/oxabl-project/oxabl/issues/578)) ([0563621](https://github.com/oxabl-project/oxabl/commit/056362150cd9572882909b436ece4758ab78d775))
* **lsp:** wait for a slow daemon start ([#545](https://github.com/oxabl-project/oxabl/issues/545)) ([8445706](https://github.com/oxabl-project/oxabl/commit/8445706fc1fa4ecd00a4d70335fef03cfffd8bc7))


### Performance Improvements

* **check:** build each file's SourceMap once ([#571](https://github.com/oxabl-project/oxabl/issues/571)) ([2285153](https://github.com/oxabl-project/oxabl/commit/2285153fbd06ff75129daa8797c53ea7e01789e8))
* **check:** find SHARED producers with one expansion and a token scan ([#582](https://github.com/oxabl-project/oxabl/issues/582)) ([c0da43d](https://github.com/oxabl-project/oxabl/commit/c0da43da8f68f284a421fa5e7c9cbb235cf76a2d))
* **lsp:** resolve the reference lenses of a file in one search ([#592](https://github.com/oxabl-project/oxabl/issues/592)) ([91d9306](https://github.com/oxabl-project/oxabl/commit/91d930645dbc1d54ae5e9ec4a3c0eddc194bfc9b))
* **schema:** cache the loaded schema between runs and parse .df words without strings ([#590](https://github.com/oxabl-project/oxabl/issues/590)) ([03b035a](https://github.com/oxabl-project/oxabl/commit/03b035ae384c95a461a33cfacf9017f5bb881d6b))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0

## [1.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.4.0...oxabl_common-v1.5.0) (2026-11-25)


### Features

* **lsp:** semantic tokens for the names oxabl resolves ([0e04b4c](https://github.com/oxabl-project/oxabl/commit/0e04b4c154c2811773002c1c2dffe56c86a3151a))

## [1.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.3.1...oxabl_common-v1.4.0) (2026-11-24)


### Features

* **lsp:** folding and selection ranges from the syntax tree ([39ffd97](https://github.com/oxabl-project/oxabl/commit/39ffd97cfc343ee634472870c8d676b42f5200de))
* **lsp:** hover with types, signatures, built-in docs and schema fields ([ca50283](https://github.com/oxabl-project/oxabl/commit/ca502838f6343f5f28a225df5e8b64020b304263))
* **lsp:** inlay hints for locks, index, buffer scope and transactions ([5358467](https://github.com/oxabl-project/oxabl/commit/535846717f49af4de07e31280201cd7f76de8cbd))
* **lsp:** related locations on unknown-value and handle-leak diagnostics ([2bd42ec](https://github.com/oxabl-project/oxabl/commit/2bd42ec174d6051e58327e78277516accbdb172b))
* **workspace:** detect XCODE-encrypted source and skip it with one message ([a07fa67](https://github.com/oxabl-project/oxabl/commit/a07fa6756fa4dafdd4e408ba36cce8815b90c854))


### Bug Fixes

* **analysis:** look up substitution sites in a set, not a list ([70c2fbe](https://github.com/oxabl-project/oxabl/commit/70c2fbe8fdbbe07a0290368a87865c68ebe3d3bc))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0

## [1.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.3.0...oxabl_common-v1.3.1) (2026-11-23)


### Bug Fixes

* **preprocessor:** long lines and runs of unclosed braces cost memory and time in line with the input ([322fc7b](https://github.com/oxabl-project/oxabl/commit/322fc7b9e4edfe2601d03060c3508b3b0e0eb81c))

## [1.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.2.2...oxabl_common-v1.3.0) (2026-11-20)


### Features

* ABL document outline, and no-setup defaults for the editor ([375b8c4](https://github.com/oxabl-project/oxabl/commit/375b8c4704d4de20e8104c188fb0b9b7d6f2f855))
* **pipeline:** document outline contract ([8083056](https://github.com/oxabl-project/oxabl/commit/808305661312c226313a005332e67a57159e89a8))


### Bug Fixes

* **parser:** stop at a nesting and chain limit, and parse on a stack of known size ([7b741da](https://github.com/oxabl-project/oxabl/commit/7b741dae5637ba90408c8ac0a857464a5c44ee13))
* **parser:** stop at a nesting and chain limit, and parse on a stack of known size ([e39f9c0](https://github.com/oxabl-project/oxabl/commit/e39f9c0922816300faf35657e8294cc713410354))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0

## [1.2.2](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.2.1...oxabl_common-v1.2.2) (2026-11-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0

## [1.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.2.0...oxabl_common-v1.2.1) (2026-10-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0

## [1.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.1.0...oxabl_common-v1.2.0) (2026-10-14)


### Features

* **common:** resolve lint settings by rule name, group and file scope ([b004465](https://github.com/oxabl-project/oxabl/commit/b004465cad6d0fd26b112b3bc29d4b7467066615))


### Bug Fixes

* **lint:** rank group toggles below rule settings and warn on an override with no files ([e31d5f8](https://github.com/oxabl-project/oxabl/commit/e31d5f8295aebeb94fbaff09a1106f185b38ed73))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 1.0.0 to 2.0.0

## [1.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v1.0.0...oxabl_common-v1.1.0) (2026-08-12)


### Features

* answer who depends on this, and what must rebuild ([#164](https://github.com/oxabl-project/oxabl/issues/164)) ([9284e18](https://github.com/oxabl-project/oxabl/commit/9284e1887efb00788532209495108d750b1a97b8))

## [1.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v0.5.0...oxabl_common-v1.0.0) (2026-08-04)


### ⚠ BREAKING CHANGES

* **api:** `oxabl::parse`, `oxabl::analyze`, `oxabl::analyze_with_fs`, and `oxabl_formatter::format_source` are deprecated in favor of their `try_*` siblings. They still compile and behave identically; callers denying deprecation warnings will need to migrate or allow them.

### Features

* **api:** diagnostic renderer, Display, and serde on the diagnostic family ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#114](https://github.com/oxabl-project/oxabl/issues/114)) ([0681257](https://github.com/oxabl-project/oxabl/commit/068125785a379b1ba5d0a5ec59b71138841d5312))
* **api:** panic-safe parse, analyze, and format entry points, and browser crash recovery ([#135](https://github.com/oxabl-project/oxabl/issues/135)) ([2e87258](https://github.com/oxabl-project/oxabl/commit/2e8725842c6ed1266607b36023a6b58f4c289ad0))
* **ast:** comment side-table on Program + blank-line detection ([#92](https://github.com/oxabl-project/oxabl/issues/92)) ([2d6b92e](https://github.com/oxabl-project/oxabl/commit/2d6b92e9f4e4770cbb5bdef70778345760d8d459))
* **lint:** add block-var-used-outside advisory (LINT0005) ([#123](https://github.com/oxabl-project/oxabl/issues/123)) ([e870d5b](https://github.com/oxabl-project/oxabl/commit/e870d5bb228cf442af933d9c257ab8b569bba726))
* **lsp:** ship `oxabl lsp` diagnostics-to-editor skeleton ([#90](https://github.com/oxabl-project/oxabl/issues/90)) ([d025e3d](https://github.com/oxabl-project/oxabl/commit/d025e3da8f97337e66d4ead1685ae38f88573adf))
* **oxabl_semantic:** add crate skeleton and declare pass (Phase 3) ([c3db693](https://github.com/oxabl-project/oxabl/commit/c3db69311129aa3a79143112f1975a7f828da99d))
* **oxabl_semantic:** crate skeleton and declare pass (Phase 3) ([f155645](https://github.com/oxabl-project/oxabl/commit/f155645048552a34860a0074527b1777a3c12550))
* **pipeline:** wire cross-file resolution into every client, and prove they agree ([#148](https://github.com/oxabl-project/oxabl/issues/148)) ([967331b](https://github.com/oxabl-project/oxabl/commit/967331bc7b4a0ae288dc5398a9f1c01d4be9278a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 0.5.0 to 1.0.0

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v0.4.0...oxabl_common-v0.5.0) (2026-04-16)


### Features

* **common:** add FileId, FileSet, FileSpan, and Diagnostic types ([4df4d45](https://github.com/oxabl-project/oxabl/commit/4df4d45443a18b890eced304cb2e65b11151fe63))


### Bug Fixes

* **cargo:** bump versions ([1ac918e](https://github.com/oxabl-project/oxabl/commit/1ac918eec08c73ddc04ada8e1e16a6956cd3c102))

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v0.3.0...oxabl_common-v0.4.0) (2026-04-13)


### Features

* **bench:** expand benchmark suite to cover parser, lexer scenarios, and source map ([18c6681](https://github.com/oxabl-project/oxabl/commit/18c6681ab28e2097fdff15c647841d95ff49fb51))
* **bench:** expand benchmark suite to parser, lexer scenarios, and source map ([36abc32](https://github.com/oxabl-project/oxabl/commit/36abc32aebd88514f1fcd203b9da0c9a4eb3d88a))

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v0.2.0...oxabl_common-v0.3.0) (2026-04-03)


### Features

* **workspace:** Add publish job to release workflow and add required fields to crates ([e819219](https://github.com/oxabl-project/oxabl/commit/e81921955ff078af912aa3e590673ffe3ed576fa))
* **workspace:** Add publish job to release workflow and add required… ([439b2f5](https://github.com/oxabl-project/oxabl/commit/439b2f5397bc899948fd38227fe98f7b667c18db))

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v0.1.0...oxabl_common-v0.2.0) (2026-04-03)


### Features

* **common:** Added common lib with Source Map ([b1ae472](https://github.com/oxabl-project/oxabl/commit/b1ae472e081cc8b01f86d3e14f255e96ad63fe9f))


### Bug Fixes

* **common:** Make doc test runnable ([e8d2102](https://github.com/oxabl-project/oxabl/commit/e8d210256fae6418c40fb4e1a38abc863b796f09))
* **workspace:** release please and circular dependency ([3118dad](https://github.com/oxabl-project/oxabl/commit/3118dada817296527564fdea053a8c036b8c0ed3))
