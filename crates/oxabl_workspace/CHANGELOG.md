# Changelog

## [8.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v7.0.0...oxabl_workspace-v8.0.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **build:** the compile key and the environment identity are v2, so every unit compiles once and no v1 cache entry is used.
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945))

### Features

* **build:** compile the classes of [build].entry_classes from their own directory ([#947](https://github.com/oxabl-project/oxabl/issues/947)) ([0664e19](https://github.com/oxabl-project/oxabl/commit/0664e1906e4df573d704d3d4f4a3e01e8274c2c3))
* **build:** keep the users of a class whose signature did not change ([#993](https://github.com/oxabl-project/oxabl/issues/993)) ([295e17a](https://github.com/oxabl-project/oxabl/commit/295e17a096ba9ee7715a9078ce96073d0d2a40a6))
* **builtin:** built-in classes from a reflected catalog ([#872](https://github.com/oxabl-project/oxabl/issues/872)) ([3e4f393](https://github.com/oxabl-project/oxabl/commit/3e4f393a86942b21abb32f7214dac9b99161c9e8))
* **check:** baseline ratchet, whole-span baseline hashes, SARIF and GitHub output ([#959](https://github.com/oxabl-project/oxabl/issues/959)) ([abaee3d](https://github.com/oxabl-project/oxabl/commit/abaee3d77300e2f35e3e7da149a96c0b29d41d2e))
* **cli:** choose oxabl.toml by one rule, and read sources in the configured encoding everywhere ([#989](https://github.com/oxabl-project/oxabl/issues/989)) ([09e59eb](https://github.com/oxabl-project/oxabl/commit/09e59eba2a219609e748789f951c07e5e9e99690))
* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* **lint:** classify sensitive database fields, and report where they leave the program ([#974](https://github.com/oxabl-project/oxabl/issues/974)) ([411eafc](https://github.com/oxabl-project/oxabl/commit/411eafc5d003dea6cf01a6b4968453fd18f2c97d))
* **lint:** report unsafe database writes and broken class contracts ([#971](https://github.com/oxabl-project/oxabl/issues/971)) ([09121a3](https://github.com/oxabl-project/oxabl/commit/09121a352e32ee53519985529f59b921a7b06c8b))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988)) ([2787899](https://github.com/oxabl-project/oxabl/commit/278789937c7b20ed893b118526b6d8ae36a690de))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997)) ([a01e209](https://github.com/oxabl-project/oxabl/commit/a01e209baafbe64448ea85a0eeb08f6da97728f6))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945)) ([0feab92](https://github.com/oxabl-project/oxabl/commit/0feab92b20d63c7e3a3923eae0a7703243408fae))
* **style:** a preset key in [workspace.style] ([#856](https://github.com/oxabl-project/oxabl/issues/856)) ([8bcda6e](https://github.com/oxabl-project/oxabl/commit/8bcda6e73c8b5c624ca9e8429b1d2c82d670f221))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_sys bumped from 0.2.0 to 0.2.1

## [7.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v6.1.0...oxabl_workspace-v7.0.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **workspace:** read OXABL_DLC_SOURCES at the edge, not inside resolve ([#926](https://github.com/oxabl-project/oxabl/issues/926))
* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.

### Features

* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))
* **workspace:** read sources in the single-byte code pages of OpenEdge ([#922](https://github.com/oxabl-project/oxabl/issues/922)) ([5e48a53](https://github.com/oxabl-project/oxabl/commit/5e48a53fc544f4b986b50091beabb72c1774780c))


### Bug Fixes

* **workspace:** read OXABL_DLC_SOURCES at the edge, not inside resolve ([#926](https://github.com/oxabl-project/oxabl/issues/926)) ([c5d8833](https://github.com/oxabl-project/oxabl/commit/c5d8833e012c1d705653db998345f659a3e54354))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.1 to 5.0.0

## [6.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v6.0.1...oxabl_workspace-v6.1.0) (2026-12-07)


### Features

* **cli:** add oxabl init to scaffold oxabl.toml ([#891](https://github.com/oxabl-project/oxabl/issues/891)) ([9136892](https://github.com/oxabl-project/oxabl/commit/913689214033c8e76fb95f9fcbace48209c4f583))

## [6.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v6.0.0...oxabl_workspace-v6.0.1) (2026-12-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_ast bumped from 9.0.0 to 9.0.1

## [6.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v5.0.0...oxabl_workspace-v6.0.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 3.0.0 to 4.0.0

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v4.0.0...oxabl_workspace-v5.0.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))

### Features

* **build:** key encrypted units by the files they could read ([#719](https://github.com/oxabl-project/oxabl/issues/719)) ([4a02a38](https://github.com/oxabl-project/oxabl/commit/4a02a38e42a0dfc023b01ea328ab06959f617b39))
* **build:** run an optional startup program in each build worker ([#730](https://github.com/oxabl-project/oxabl/issues/730)) ([8954534](https://github.com/oxabl-project/oxabl/commit/895453431630d89c450bd842e167dcf4e3cc7b43))
* **vscode:** run a program and open the OpenEdge tools ([#726](https://github.com/oxabl-project/oxabl/issues/726)) ([d3bb0f2](https://github.com/oxabl-project/oxabl/commit/d3bb0f23fbc684ba469b2ff17a4198266d83bbdc))
* **wasm:** open a virtual project in the browser engine ([#651](https://github.com/oxabl-project/oxabl/issues/651)) ([d743cdb](https://github.com/oxabl-project/oxabl/commit/d743cdbe5f546e5b3d0a60bff6017023848f6a82))


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **daemon:** share the facts of a workspace pass across its threads and keep the file list ([#647](https://github.com/oxabl-project/oxabl/issues/647)) ([c44af58](https://github.com/oxabl-project/oxabl/commit/c44af589f375ce9e1ab9b9ad3ca6ca89ca8ce792))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_ast bumped from 8.0.0 to 9.0.0

## [4.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.8.0...oxabl_workspace-v4.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_style bumped from 0.2.1 to 0.3.0

## [3.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.7.1...oxabl_workspace-v3.8.0) (2026-11-27)


### Features

* **lsp:** code completion for keywords, snippets and names in scope ([#534](https://github.com/oxabl-project/oxabl/issues/534)) ([e600394](https://github.com/oxabl-project/oxabl/commit/e6003942dd5ee81663503acc3ed0422689f80348))
* **lsp:** complete records, fields, RUN targets, include files and preprocessor names ([#546](https://github.com/oxabl-project/oxabl/issues/546)) ([6d30754](https://github.com/oxabl-project/oxabl/commit/6d30754e74636091f7c90fc981dd98b5e5b2823c))


### Performance Improvements

* **check:** index each file once for the run, and design one unit for each text ([#591](https://github.com/oxabl-project/oxabl/issues/591)) ([e0793f4](https://github.com/oxabl-project/oxabl/commit/e0793f470b87704020328d26fe4b495ab27d9cdb))
* **daemon:** cut the fixed cost of a workspace pass ([#611](https://github.com/oxabl-project/oxabl/issues/611)) ([2a3c781](https://github.com/oxabl-project/oxabl/commit/2a3c781abbc06dfad83963a134ae136b53d6e960))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_ast bumped from 6.0.0 to 7.0.0

## [3.7.1](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.7.0...oxabl_workspace-v3.7.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.4.0 to 1.5.0

## [3.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.6.2...oxabl_workspace-v3.7.0) (2026-11-24)


### Features

* **lsp:** dim inactive preprocessor regions ([cc57d5e](https://github.com/oxabl-project/oxabl/commit/cc57d5efd24bbb6b6880abc6276ec0f7460133f6))
* **workspace:** detect XCODE-encrypted source and skip it with one message ([a07fa67](https://github.com/oxabl-project/oxabl/commit/a07fa6756fa4dafdd4e408ba36cce8815b90c854))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_ast bumped from 5.0.0 to 6.0.0

## [3.6.2](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.6.1...oxabl_workspace-v3.6.2) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.0 to 1.3.1

## [3.6.1](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.6.0...oxabl_workspace-v3.6.1) (2026-11-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_ast bumped from 4.0.0 to 5.0.0

## [3.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.5.0...oxabl_workspace-v3.6.0) (2026-11-18)


### Features

* **build:** r-code beside the source with [build].rcode = "beside-source" ([c4c88a7](https://github.com/oxabl-project/oxabl/commit/c4c88a7de0162dcf0a9fd792f699405125a2aa9d))
* **build:** r-code beside the source with [build].rcode = "beside-source" ([e317d75](https://github.com/oxabl-project/oxabl/commit/e317d758247fceab45b13d82891f9025b6d7bb04))

## [3.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.4.0...oxabl_workspace-v3.5.0) (2026-11-13)


### Features

* **build:** bind verification to the cache mode and pace schema checks by a time budget ([642c8ce](https://github.com/oxabl-project/oxabl/commit/642c8ce19cd43a2aa336bf61e88ef1d20244e268))
* **build:** bind verification to the cache mode and pace V2 by a time budget ([1ef6165](https://github.com/oxabl-project/oxabl/commit/1ef616561087ca27bdd69de0408313cd154745de))

## [3.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.3.0...oxabl_workspace-v3.4.0) (2026-11-11)


### Features

* **config:** turn diagnostics and formatting on or off in [workspace.features] ([5f9d715](https://github.com/oxabl-project/oxabl/commit/5f9d715a394471319298f6895077ba9179d408c1))
* **config:** turn diagnostics and formatting on or off in [workspace.features] ([55e57ec](https://github.com/oxabl-project/oxabl/commit/55e57ecef9141909908b7416593d21b983f70932))

## [3.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.2.0...oxabl_workspace-v3.3.0) (2026-11-06)


### Features

* **build:** config overlay, effective config, and the wrapper guide ([df21e74](https://github.com/oxabl-project/oxabl/commit/df21e74656c08b87ee18828621f65e49e435b5f1))
* **build:** graph store, incremental refresh and oxabl build --plan ([50d3004](https://github.com/oxabl-project/oxabl/commit/50d3004216da610003c27a3a1430bdb97fdfcbe3))
* **build:** merge an overlay over oxabl.toml and print the effective configuration ([5d26d87](https://github.com/oxabl-project/oxabl/commit/5d26d877d70be0423690310fa05442d8405367f3))
* **build:** verify compile results and cache them in a local cache ([f87a7b0](https://github.com/oxabl-project/oxabl/commit/f87a7b04a2784c79dc74f621e993b3ec49b10f06))
* **build:** verify compile results and cache them in a local cache ([61ba98e](https://github.com/oxabl-project/oxabl/commit/61ba98e6b856bdc08bb5814bf09c090a9ca15010))
* **pipeline:** observed analysis for the build tool's refresh ([af09fc0](https://github.com/oxabl-project/oxabl/commit/af09fc059328ea814d51b0a481e1cc2f7e64f65f))
* **workspace:** add an observing file system ([fd23836](https://github.com/oxabl-project/oxabl/commit/fd2383655ebbc6d890f80dbd9d0b9c447f6fbcd7))
* **workspace:** add the [build] tables, [workspace.sources].dlc and $DLC include path entries ([4dae3e6](https://github.com/oxabl-project/oxabl/commit/4dae3e69e8308fb3a2ccaf2982cc2f7339a5b62e))


### Bug Fixes

* **cli:** the schema lists every encoding the binary accepts ([791ada6](https://github.com/oxabl-project/oxabl/commit/791ada6192e3db1e11269985e08402efba2b808b))
* **cli:** user-facing gaps found while writing the user docs ([d34d5e7](https://github.com/oxabl-project/oxabl/commit/d34d5e790391fddecf68ced90ba79edd8c20e432))


### Performance Improvements

* make the noisy preprocessor benchmarks deterministic ([8f93dec](https://github.com/oxabl-project/oxabl/commit/8f93dec385ce1e57f3adeaf42bbff922440ffdf5))
* **workspace:** unseeded hasher for the in-memory file system ([e85871a](https://github.com/oxabl-project/oxabl/commit/e85871a16e4287848ecb8f962ae306e1e1074618))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_style bumped from 0.2.0 to 0.2.1

## [3.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.1.0...oxabl_workspace-v3.2.0) (2026-10-20)


### Features

* **index:** let a client cap the threads the known-file scans use ([950eae5](https://github.com/oxabl-project/oxabl/commit/950eae56a6af3b43288c2e66efefbe41ba219def))


### Bug Fixes

* **workspace:** keep only failures a file gives in CachedFileSystem ([f593c1e](https://github.com/oxabl-project/oxabl/commit/f593c1efbabee73043e8537f1c885b42e3160a50))


### Performance Improvements

* **index:** scan known files outside the memo lock, and CachedFileSystem fixes ([e506994](https://github.com/oxabl-project/oxabl/commit/e506994ce48ac4f6dc98644cf9046ebb27d3e439))

## [3.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v3.0.0...oxabl_workspace-v3.1.0) (2026-10-20)


### Features

* **workspace:** add CachedFileSystem, which reads and resolves each file once per run ([dadac85](https://github.com/oxabl-project/oxabl/commit/dadac85e4f7a56f947373b992d313b5b202cd378))


### Bug Fixes

* **workspace:** let CachedFileSystem wrap an unsized filesystem instead of adding blanket impls ([a07d79b](https://github.com/oxabl-project/oxabl/commit/a07d79becfa5d1a2fc79e5dfc1ae8493ff443ca0))


### Performance Improvements

* **pipeline:** share one index and include cache across a workspace walk's threads ([0776695](https://github.com/oxabl-project/oxabl/commit/0776695113f8869a459cf595a9ef000edc660711))
* **workspace:** keep a file's text from its third read, so compile roots cost no memory ([e4a64ab](https://github.com/oxabl-project/oxabl/commit/e4a64ab69894be72faeb3e7ea1749936be323b11))

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v2.0.0...oxabl_workspace-v3.0.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **workspace:** `SourcesConfig` gains the public fields `encoding` and `fallback_encoding`, and `PipelineConfig` gains the public field `decoding`. Code that builds either with a struct literal must set them.
* **workspace:** `SourcesConfig` has a new pub field, `root_relative_include_paths`; `PipelineConfig` has a new pub field, `root_relative_include_paths`; `IncludeContext` has a new pub field, `root_relative_paths`.
* **workspace:** SourcesConfig and PipelineConfig gain a pub root_extensions field.
* **index:** SourcesConfig and PipelineConfig gain a pub case_insensitive_lookup field.

### Features

* **index:** add opt-in case-insensitive class and program lookup ([6b14dc8](https://github.com/oxabl-project/oxabl/commit/6b14dc808ed1118c3634eee3a59cd47f6f44afe9)), closes [#214](https://github.com/oxabl-project/oxabl/issues/214)
* **workspace:** make the root extension set configurable ([8994bb4](https://github.com/oxabl-project/oxabl/commit/8994bb4b21dc869b3c05be77310dd8324049b7e8)), closes [#143](https://github.com/oxabl-project/oxabl/issues/143)
* **workspace:** read source files in a configured encoding ([68164e3](https://github.com/oxabl-project/oxabl/commit/68164e3e46912235b76836838879080fc17f0869))
* **workspace:** search each root's own directory first with root_relative_include_paths ([1793dc7](https://github.com/oxabl-project/oxabl/commit/1793dc7d65eaba696cf115172a04422b2f5b061a))


### Bug Fixes

* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_ast bumped from 2.0.0 to 3.0.0

## [2.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v1.0.3...oxabl_workspace-v2.0.0) (2026-10-14)


### ⚠ BREAKING CHANGES

* **workspace:** PreprocessorConfig has two new public fields, databases and database_types, so a struct literal that names every field no longer compiles. Build it with `..PreprocessorConfig::default()`.
* **workspace:** LintConfig is no longer Copy and its six fields are replaced by settings (enable, disable, rules) and overrides. set_by_name is replaced by set_rule. LintConfig::default() configures nothing; default severities come from the rule registry.
* **workspace:** PipelineConfig gains the public run_extensions field.
* **workspace:** WorkspaceSection gains the public preprocessor field.

### Features

* **cli:** check context-free strict rules in the include files of a walked tree ([7b931f0](https://github.com/oxabl-project/oxabl/commit/7b931f0770f0149ff22c6f0c35658085682797c5))
* **workspace:** add the [workspace.preprocessor] table ([e6ec64c](https://github.com/oxabl-project/oxabl/commit/e6ec64ce71b20259773cd61f2224f70f6839d19f)), closes [#216](https://github.com/oxabl-project/oxabl/issues/216)
* **workspace:** configure lint groups and per-directory overrides ([df7caab](https://github.com/oxabl-project/oxabl/commit/df7caab473d4d5749ff37282371f406c33f5ee9d))
* **workspace:** configure the extension order for an extensionless RUN ([77c1e5f](https://github.com/oxabl-project/oxabl/commit/77c1e5fdf2dfee4b9264122c8f838310a2af0bc1))
* **workspace:** list the connected databases in [workspace.preprocessor] ([5a6f721](https://github.com/oxabl-project/oxabl/commit/5a6f721de461f6bb48f811707f65a4dff3992ee8))


### Bug Fixes

* **index:** probe every spelling of a run extension and normalize hand-built lists ([94ec29a](https://github.com/oxabl-project/oxabl/commit/94ec29a841e850330176b05130b55b5e14c3d045))
* **lint:** rank group toggles below rule settings and warn on an override with no files ([e31d5f8](https://github.com/oxabl-project/oxabl/commit/e31d5f8295aebeb94fbaff09a1106f185b38ed73))
* **preprocessor:** close the last silent branch choices in &IF evaluation ([5d9fc53](https://github.com/oxabl-project/oxabl/commit/5d9fc53be1ad38b960e3dbf06a070a4843cc154e))
* **preprocessor:** evaluate the functions an &IF names, or say it guessed ([026e29e](https://github.com/oxabl-project/oxabl/commit/026e29e4fc9fff19a17ace4b872f2210d15129da))
* **preprocessor:** treat a database list inferred from schema files as partial ([c26de87](https://github.com/oxabl-project/oxabl/commit/c26de8751a8a8af649c800503e79f9c8e8eb7da1))
* **preprocessor:** treat LDBNAME and DBTYPE of DICTDB as a gap under an inferred database list ([4f9e563](https://github.com/oxabl-project/oxabl/commit/4f9e5635008d93acbf1433aa68e6e906f3fbf05c))
* **workspace:** validate run_extensions at config load ([df81dd9](https://github.com/oxabl-project/oxabl/commit/df81dd992aeb3a7bad07fadabdfb5ec46b5106e1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_ast bumped from 1.0.0 to 2.0.0

## [1.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v1.0.2...oxabl_workspace-v1.0.3) (2026-09-21)


### Bug Fixes

* analyze include roots as fragments ([#166](https://github.com/oxabl-project/oxabl/issues/166)) ([dba8a3c](https://github.com/oxabl-project/oxabl/commit/dba8a3cb0cdea9f753ae6e1161bd36aeb3014409))

## [1.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v1.0.1...oxabl_workspace-v1.0.2) (2026-08-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_style bumped from 0.1.0 to 0.2.0

## [1.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v1.0.0...oxabl_workspace-v1.0.1) (2026-08-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.0.0 to 1.1.0

## [1.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v0.4.0...oxabl_workspace-v1.0.0) (2026-08-04)


### ⚠ BREAKING CHANGES

* **pipeline:** `oxabl check` no longer reports parse conformance. It lints and reports formatting drift, and its --json shape has changed accordingly. The previous behaviour, report text, --json shape, and exit codes are available unchanged as `oxabl conformance`.

### Features

* auto-load oxabl.toml include paths + loud unresolvable-include diagnostic ([6447178](https://github.com/oxabl-project/oxabl/commit/64471788cd3436c8f62fe64b8f9b5d6684c03550))
* auto-load oxabl.toml include paths + loud unresolvable-include diagnostic ([bf346d8](https://github.com/oxabl-project/oxabl/commit/bf346d80b5e9d9b390a7fa3ffa4e38c6dbd7023f))
* **cli:** oxabl format CLI + oxabl.toml [workspace.style] discovery (Track B slice 4) ([#94](https://github.com/oxabl-project/oxabl/issues/94)) ([a290fed](https://github.com/oxabl-project/oxabl/commit/a290fedee88b31e21e668b992c35a494428df39a))
* **lint:** add block-var-used-outside advisory (LINT0005) ([#123](https://github.com/oxabl-project/oxabl/issues/123)) ([e870d5b](https://github.com/oxabl-project/oxabl/commit/e870d5bb228cf442af933d9c257ab8b569bba726))
* **lint:** credit table parameters, split dead stores into LINT0006 ([#129](https://github.com/oxabl-project/oxabl/issues/129)) ([d539c31](https://github.com/oxabl-project/oxabl/commit/d539c31d7b90cfac43b54a9370adbe5097130268))
* **lsp:** ship `oxabl lsp` diagnostics-to-editor skeleton ([#90](https://github.com/oxabl-project/oxabl/issues/90)) ([d025e3d](https://github.com/oxabl-project/oxabl/commit/d025e3da8f97337e66d4ead1685ae38f88573adf))
* **pipeline:** one shared lint and format run behind every client ([#140](https://github.com/oxabl-project/oxabl/issues/140)) ([58d961e](https://github.com/oxabl-project/oxabl/commit/58d961e7d9b77e8887c78ee69580e60cc07f279f))
* **vscode:** LSP client extension for format-on-save and diagnostics ([#104](https://github.com/oxabl-project/oxabl/issues/104)) ([cff70d7](https://github.com/oxabl-project/oxabl/commit/cff70d736da22dc8811293dad5539e7899a9275e))


### Bug Fixes

* resolve PR [#140](https://github.com/oxabl-project/oxabl/issues/140) review findings ([#141](https://github.com/oxabl-project/oxabl/issues/141)) ([dd0849e](https://github.com/oxabl-project/oxabl/commit/dd0849ea72d38ee68c404af1d2414b093ef64459))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_ast bumped from 0.5.0 to 1.0.0

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v0.3.0...oxabl_workspace-v0.4.0) (2026-04-16)


### Features

* **workspace:** add oxabl_workspace crate with config, file system, and file discovery ([02b4e67](https://github.com/oxabl-project/oxabl/commit/02b4e672ab34afecc7e0277bfdd90dbc18a529ed))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 0.4.0 to 0.5.0
