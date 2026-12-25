# Changelog

## [0.14.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.13.0...oxabl_build-v0.14.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **build:** the compile key and the environment identity are v2, so every unit compiles once and no v1 cache entry is used.
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **build:** compile the classes of [build].entry_classes from their own directory ([#947](https://github.com/oxabl-project/oxabl/issues/947)) ([0664e19](https://github.com/oxabl-project/oxabl/commit/0664e1906e4df573d704d3d4f4a3e01e8274c2c3))
* **build:** keep the users of a class whose signature did not change ([#993](https://github.com/oxabl-project/oxabl/issues/993)) ([295e17a](https://github.com/oxabl-project/oxabl/commit/295e17a096ba9ee7715a9078ce96073d0d2a40a6))
* **build:** the class signature and schema use that a smaller compile key needs ([#979](https://github.com/oxabl-project/oxabl/issues/979)) ([0d8a3b6](https://github.com/oxabl-project/oxabl/commit/0d8a3b6edd3a8c47b7d4c1af69692ecf72796e96))
* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997)) ([a01e209](https://github.com/oxabl-project/oxabl/commit/a01e209baafbe64448ea85a0eeb08f6da97728f6))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945)) ([0feab92](https://github.com/oxabl-project/oxabl/commit/0feab92b20d63c7e3a3923eae0a7703243408fae))
* **style:** a preset key in [workspace.style] ([#856](https://github.com/oxabl-project/oxabl/issues/856)) ([8bcda6e](https://github.com/oxabl-project/oxabl/commit/8bcda6e73c8b5c624ca9e8429b1d2c82d670f221))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987)) ([853adcf](https://github.com/oxabl-project/oxabl/commit/853adcf1a473e244e4c3c980239d8ea62a8e15e7))


### Bug Fixes

* **build:** give each cache store its own directory on Windows, and make load-dependent tests wait for events ([#958](https://github.com/oxabl-project/oxabl/issues/958)) ([e047c99](https://github.com/oxabl-project/oxabl/commit/e047c99fb9e19a0a89bc15019b27bca622ae0e6b))
* **build:** say why a compile key changed, and keep the logs of a running view ([#952](https://github.com/oxabl-project/oxabl/issues/952)) ([f882794](https://github.com/oxabl-project/oxabl/commit/f88279427b1f70abf0b8aa93c0cc770fdc9d94de))
* **daemon:** keep one daemon after an update, and keep its exit reason ([#962](https://github.com/oxabl-project/oxabl/issues/962)) ([0016b01](https://github.com/oxabl-project/oxabl/commit/0016b01643325de45c3762368100c9055204cf9d))


### Performance Improvements

* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_effects bumped from 0.6.0 to 0.7.0
    * oxabl_index bumped from 11.0.0 to 12.0.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_pipeline bumped from 9.0.0 to 10.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_semantic bumped from 11.0.0 to 12.0.0
    * oxabl_sys bumped from 0.2.0 to 0.2.1
    * oxabl_workspace bumped from 7.0.0 to 8.0.0
  * dev-dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_analyze bumped from 9.0.0 to 10.0.0

## [0.13.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.12.3...oxabl_build-v0.13.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **workspace:** read OXABL_DLC_SOURCES at the edge, not inside resolve ([#926](https://github.com/oxabl-project/oxabl/issues/926))
* **build:** read a cache.toml with the [login] table, and refuse one the client cannot read ([#909](https://github.com/oxabl-project/oxabl/issues/909))

### Features

* **build:** keep compiler warnings across builds and print a build log ([#924](https://github.com/oxabl-project/oxabl/issues/924)) ([4ecefa1](https://github.com/oxabl-project/oxabl/commit/4ecefa1e2852c077b0d68db689fe3b77dfe9397c))
* **workspace:** read sources in the single-byte code pages of OpenEdge ([#922](https://github.com/oxabl-project/oxabl/issues/922)) ([5e48a53](https://github.com/oxabl-project/oxabl/commit/5e48a53fc544f4b986b50091beabb72c1774780c))


### Bug Fixes

* **build:** give a compile key to units with macro-made includes, dead-branch includes and odd &IF conditions ([#923](https://github.com/oxabl-project/oxabl/issues/923)) ([fb6b210](https://github.com/oxabl-project/oxabl/commit/fb6b2102420bd9c377bb8b460a04f98fb0018911))
* **build:** read a cache.toml with the [login] table, and refuse one the client cannot read ([#909](https://github.com/oxabl-project/oxabl/issues/909)) ([1173f0a](https://github.com/oxabl-project/oxabl/commit/1173f0a1aff985873c681726db924f21967b6b5f)), closes [#814](https://github.com/oxabl-project/oxabl/issues/814)
* **deps:** patch security advisories (salsa, rusqlite, serde_json, rustls, vite, vitest and others) ([#935](https://github.com/oxabl-project/oxabl/issues/935)) ([ff5690c](https://github.com/oxabl-project/oxabl/commit/ff5690cf33425c9782f6184e9e09e7f0127161c9))
* **workspace:** read OXABL_DLC_SOURCES at the edge, not inside resolve ([#926](https://github.com/oxabl-project/oxabl/issues/926)) ([c5d8833](https://github.com/oxabl-project/oxabl/commit/c5d8833e012c1d705653db998345f659a3e54354))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_effects bumped from 0.5.3 to 0.6.0
    * oxabl_index bumped from 10.0.2 to 11.0.0
    * oxabl_pipeline bumped from 8.0.2 to 9.0.0
    * oxabl_semantic bumped from 10.0.2 to 11.0.0
    * oxabl_workspace bumped from 6.1.0 to 7.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.2 to 6.0.0

## [0.12.3](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.12.2...oxabl_build-v0.12.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.5.2 to 0.5.3
    * oxabl_index bumped from 10.0.1 to 10.0.2
    * oxabl_pipeline bumped from 8.0.1 to 8.0.2
    * oxabl_semantic bumped from 10.0.1 to 10.0.2
    * oxabl_workspace bumped from 6.0.1 to 6.1.0

## [0.12.2](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.12.1...oxabl_build-v0.12.2) (2026-12-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_effects bumped from 0.5.1 to 0.5.2
    * oxabl_index bumped from 10.0.0 to 10.0.1
    * oxabl_pipeline bumped from 8.0.0 to 8.0.1
    * oxabl_semantic bumped from 10.0.0 to 10.0.1
    * oxabl_workspace bumped from 6.0.0 to 6.0.1
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.1 to 5.0.2

## [0.12.1](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.12.0...oxabl_build-v0.12.1) (2026-12-04)


### Bug Fixes

* **build:** replace a build store of oxabl 9.0.0 instead of failing on it ([#871](https://github.com/oxabl-project/oxabl/issues/871)) ([600373e](https://github.com/oxabl-project/oxabl/commit/600373ec8b65ceefab84ef5a2651b8fe69aae0ef))

## [0.12.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.11.0...oxabl_build-v0.12.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_effects bumped from 0.5.0 to 0.5.1
    * oxabl_index bumped from 9.0.0 to 10.0.0
    * oxabl_pipeline bumped from 7.0.0 to 8.0.0
    * oxabl_semantic bumped from 9.0.0 to 10.0.0
    * oxabl_sys bumped from 0.1.0 to 0.2.0
    * oxabl_workspace bumped from 5.0.0 to 6.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.0 to 5.0.1

## [0.11.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.10.0...oxabl_build-v0.11.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **build:** compile views (listing, debug list, XREF, preprocess) and check syntax ([#691](https://github.com/oxabl-project/oxabl/issues/691)) ([da52980](https://github.com/oxabl-project/oxabl/commit/da5298038b0788db7254a09787351b624426d065))
* **build:** key encrypted units by the files they could read ([#719](https://github.com/oxabl-project/oxabl/issues/719)) ([4a02a38](https://github.com/oxabl-project/oxabl/commit/4a02a38e42a0dfc023b01ea328ab06959f617b39))
* **build:** run an optional startup program in each build worker ([#730](https://github.com/oxabl-project/oxabl/issues/730)) ([8954534](https://github.com/oxabl-project/oxabl/commit/895453431630d89c450bd842e167dcf4e3cc7b43))
* **release:** a Windows x86_64 binary and a PowerShell installer ([#689](https://github.com/oxabl-project/oxabl/issues/689)) ([b52fbc6](https://github.com/oxabl-project/oxabl/commit/b52fbc69778f66cf7ac841c1e39563f47f7bb3b8))
* **tools:** let agents build and read compile views ([#720](https://github.com/oxabl-project/oxabl/issues/720)) ([7264dab](https://github.com/oxabl-project/oxabl/commit/7264daba07b20037a50b65ca3d58d87a43f57e13))
* **vscode:** run a program and open the OpenEdge tools ([#726](https://github.com/oxabl-project/oxabl/issues/726)) ([d3bb0f2](https://github.com/oxabl-project/oxabl/commit/d3bb0f23fbc684ba469b2ff17a4198266d83bbdc))


### Bug Fixes

* **build:** plan a unit that no build compiled as new in every plan ([#732](https://github.com/oxabl-project/oxabl/issues/732)) ([1208f7b](https://github.com/oxabl-project/oxabl/commit/1208f7bb7db1a946a754edf43e07fdab93f5f83c))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_effects bumped from 0.4.0 to 0.5.0
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 4.0.0 to 5.0.0

## [0.10.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.9.2...oxabl_build-v0.10.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_effects bumped from 0.3.11 to 0.4.0
    * oxabl_index bumped from 7.0.0 to 8.0.0
    * oxabl_pipeline bumped from 5.0.0 to 6.0.0
    * oxabl_semantic bumped from 7.0.0 to 8.0.0
    * oxabl_workspace bumped from 3.8.0 to 4.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 3.0.0 to 4.0.0

## [0.9.2](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.9.1...oxabl_build-v0.9.2) (2026-11-27)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_effects bumped from 0.3.10 to 0.3.11
    * oxabl_index bumped from 6.0.1 to 7.0.0
    * oxabl_pipeline bumped from 4.1.0 to 5.0.0
    * oxabl_semantic bumped from 6.0.1 to 7.0.0
    * oxabl_workspace bumped from 3.7.1 to 3.8.0
  * dev-dependencies
    * oxabl_lexer bumped from 2.0.5 to 3.0.0

## [0.9.1](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.9.0...oxabl_build-v0.9.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_effects bumped from 0.3.9 to 0.3.10
    * oxabl_index bumped from 6.0.0 to 6.0.1
    * oxabl_pipeline bumped from 4.0.0 to 4.1.0
    * oxabl_semantic bumped from 6.0.0 to 6.0.1
    * oxabl_workspace bumped from 3.7.0 to 3.7.1
  * dev-dependencies
    * oxabl_lexer bumped from 2.0.4 to 2.0.5

## [0.9.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.8.2...oxabl_build-v0.9.0) (2026-11-24)


### Features

* **lsp:** dim inactive preprocessor regions ([cc57d5e](https://github.com/oxabl-project/oxabl/commit/cc57d5efd24bbb6b6880abc6276ec0f7460133f6))
* **workspace:** detect XCODE-encrypted source and skip it with one message ([a07fa67](https://github.com/oxabl-project/oxabl/commit/a07fa6756fa4dafdd4e408ba36cce8815b90c854))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_effects bumped from 0.3.8 to 0.3.9
    * oxabl_index bumped from 5.3.0 to 6.0.0
    * oxabl_pipeline bumped from 3.8.0 to 4.0.0
    * oxabl_semantic bumped from 5.2.0 to 6.0.0
    * oxabl_workspace bumped from 3.6.2 to 3.7.0
  * dev-dependencies
    * oxabl_lexer bumped from 2.0.3 to 2.0.4

## [0.8.2](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.8.1...oxabl_build-v0.8.2) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_effects bumped from 0.3.7 to 0.3.8
    * oxabl_index bumped from 5.2.1 to 5.3.0
    * oxabl_pipeline bumped from 3.7.0 to 3.8.0
    * oxabl_semantic bumped from 5.1.0 to 5.2.0
    * oxabl_workspace bumped from 3.6.1 to 3.6.2
  * dev-dependencies
    * oxabl_lexer bumped from 2.0.2 to 2.0.3

## [0.8.1](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.8.0...oxabl_build-v0.8.1) (2026-11-20)


### Bug Fixes

* **parser:** stop at a nesting and chain limit, and parse on a stack of known size ([7b741da](https://github.com/oxabl-project/oxabl/commit/7b741dae5637ba90408c8ac0a857464a5c44ee13))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_effects bumped from 0.3.6 to 0.3.7
    * oxabl_index bumped from 5.2.0 to 5.2.1
    * oxabl_pipeline bumped from 3.6.1 to 3.7.0
    * oxabl_semantic bumped from 5.0.5 to 5.1.0
    * oxabl_workspace bumped from 3.6.0 to 3.6.1
  * dev-dependencies
    * oxabl_lexer bumped from 2.0.1 to 2.0.2

## [0.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.7.0...oxabl_build-v0.8.0) (2026-11-18)


### Features

* **build:** own the r-code beside the sources with a manifest ([d72c57b](https://github.com/oxabl-project/oxabl/commit/d72c57b2c4421c8f806c31505514c64b85269933))
* **build:** own the r-code beside the sources with a manifest ([1fb37fc](https://github.com/oxabl-project/oxabl/commit/1fb37fce8218a116ad360ff3595af696bb0d39e8))
* **build:** r-code beside the source with [build].rcode = "beside-source" ([c4c88a7](https://github.com/oxabl-project/oxabl/commit/c4c88a7de0162dcf0a9fd792f699405125a2aa9d))
* **build:** r-code beside the source with [build].rcode = "beside-source" ([e317d75](https://github.com/oxabl-project/oxabl/commit/e317d758247fceab45b13d82891f9025b6d7bb04))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.5 to 0.3.6
    * oxabl_index bumped from 5.1.0 to 5.2.0
    * oxabl_pipeline bumped from 3.6.0 to 3.6.1
    * oxabl_semantic bumped from 5.0.4 to 5.0.5
    * oxabl_workspace bumped from 3.5.0 to 3.6.0

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.6.0...oxabl_build-v0.7.0) (2026-11-17)


### Features

* **build:** key units that use classes under per-directory PROPATHs ([f17685f](https://github.com/oxabl-project/oxabl/commit/f17685fb429585f7d7182b3cf5b65eb7f9b206b5))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_pipeline bumped from 3.5.0 to 3.6.0

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.5.0...oxabl_build-v0.6.0) (2026-11-17)


### Features

* **build:** write a .gitignore into the directory that holds oxabl's output ([35150ca](https://github.com/oxabl-project/oxabl/commit/35150ca43b1a13855b2d2dc80825b3fa0a5d313a))
* onboarding polish: a .gitignore of oxabl's own, a first-build tooltip, notices once per workspace ([d6f7c24](https://github.com/oxabl-project/oxabl/commit/d6f7c242d7bd7c843fbe555883f060f9b3206eed))

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.4.2...oxabl_build-v0.5.0) (2026-11-16)


### Features

* **build:** report how each class name resolves under per-directory PROPATHs ([3d96f1c](https://github.com/oxabl-project/oxabl/commit/3d96f1c262f17978a2273cf7f76f98bdd334b0a7))
* **build:** report how each class name resolves under per-directory PROPATHs ([171d2b0](https://github.com/oxabl-project/oxabl/commit/171d2b065ce539494abb252c78aac250a90c3b72))


### Bug Fixes

* **build:** report compiler warnings that have no position ([fbdbddc](https://github.com/oxabl-project/oxabl/commit/fbdbddc1f322da9bb0369644bd809c727a231689))
* **build:** report compiler warnings that have no position ([07daeae](https://github.com/oxabl-project/oxabl/commit/07daeaeec05176b50681a4f8c57e77d8b32ac944))
* **build:** resolve includes of a class from its package root, as the compiler does ([954ce9c](https://github.com/oxabl-project/oxabl/commit/954ce9c1fb6d893eae9859fa15eb5f4663d9667d))
* **build:** resolve includes of a class from its package root, as the compiler does ([c95549f](https://github.com/oxabl-project/oxabl/commit/c95549f2a5e5418bc69585fcae56c02b07a3ec8d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.4 to 0.3.5
    * oxabl_index bumped from 5.0.3 to 5.1.0
    * oxabl_pipeline bumped from 3.4.2 to 3.5.0
    * oxabl_semantic bumped from 5.0.3 to 5.0.4

## [0.4.2](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.4.1...oxabl_build-v0.4.2) (2026-11-16)


### Bug Fixes

* **build:** build code bases with a PROPATH per directory ([f2fd40a](https://github.com/oxabl-project/oxabl/commit/f2fd40a2df6f25b9b87e87dfe3b80d2059b43bbd))
* **build:** give procedures of one name in different directories their own outputs ([15f6cea](https://github.com/oxabl-project/oxabl/commit/15f6cea51b8548a933271610dcdabf04106b892c))
* **build:** leave the trigger directory out of the compile key ([44a5782](https://github.com/oxabl-project/oxabl/commit/44a5782fd9edc4a018a435f5140bce04e9a4235b))

## [0.4.1](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.4.0...oxabl_build-v0.4.1) (2026-11-16)


### Bug Fixes

* **build:** read a text XREF in any code page ([e793c36](https://github.com/oxabl-project/oxabl/commit/e793c36bc5a255187a89ebd54c2b7308c2736cc9))
* **build:** read a text XREF in any code page ([8e16702](https://github.com/oxabl-project/oxabl/commit/8e16702d235212d79b9dc6927b2e175befff9cb5))

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.3.0...oxabl_build-v0.4.0) (2026-11-13)


### Features

* **build:** bind verification to the cache mode and pace schema checks by a time budget ([642c8ce](https://github.com/oxabl-project/oxabl/commit/642c8ce19cd43a2aa336bf61e88ef1d20244e268))
* **build:** bind verification to the cache mode and pace V2 by a time budget ([1ef6165](https://github.com/oxabl-project/oxabl/commit/1ef616561087ca27bdd69de0408313cd154745de))
* **build:** read the private XREF in its text form ([6e9c6a8](https://github.com/oxabl-project/oxabl/commit/6e9c6a8e623dae08ac266e640f2abe47f264d163))
* **build:** read the private XREF in its text form ([988d3cb](https://github.com/oxabl-project/oxabl/commit/988d3cb50b600a6f97b236d576a6065efa10a0ef))
* **build:** skip schema imaging when a raw digest shows no change ([85e8b1b](https://github.com/oxabl-project/oxabl/commit/85e8b1b66071a6a2698f86f3e4aa5e899c3f8cc1))
* **build:** skip schema imaging when a raw digest shows no change ([8180ffb](https://github.com/oxabl-project/oxabl/commit/8180ffb428152d2ecf2e655e356edb0c57e96b0a))


### Bug Fixes

* **build:** cover the system tables a unit can read in the schema identity ([05bc807](https://github.com/oxabl-project/oxabl/commit/05bc8071714edbbfe59ca232c80914802a59d694))
* **build:** cover the system tables a unit can read in the schema identity ([58dafa2](https://github.com/oxabl-project/oxabl/commit/58dafa22ecc066498a39e34a33d4c41ef58bd57d))
* **build:** release the workspace lock on drop, not only when its descriptor closes ([5e84ddb](https://github.com/oxabl-project/oxabl/commit/5e84ddbc2655b11a4bd53817beeb70daccd926b2))
* **build:** unlock the workspace lock before closing it ([7303f3e](https://github.com/oxabl-project/oxabl/commit/7303f3e6deeccc618f9769cf738e372a1723a7d7))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.3 to 0.3.4
    * oxabl_index bumped from 5.0.2 to 5.0.3
    * oxabl_pipeline bumped from 3.4.1 to 3.4.2
    * oxabl_semantic bumped from 5.0.2 to 5.0.3
    * oxabl_workspace bumped from 3.4.0 to 3.5.0

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.2.2...oxabl_build-v0.3.0) (2026-11-12)


### Features

* **build:** add --yield so a newer build can stop an editor's build ([863d5a7](https://github.com/oxabl-project/oxabl/commit/863d5a71bf8342647b3220ced38a4d987ca3bc99))
* **cli:** install script, self-update and build --yield ([d3dbc2e](https://github.com/oxabl-project/oxabl/commit/d3dbc2e667c41f09020c606a90253f618afdb07a))


### Bug Fixes

* **build:** iterate the jobs instead of indexing them (clippy needless_range_loop) ([1a68b5d](https://github.com/oxabl-project/oxabl/commit/1a68b5d3b7d0d19982bf8c30e93e3ab2e56f9f1a))
* **build:** satisfy clippy needless_range_loop on the newest stable ([af34987](https://github.com/oxabl-project/oxabl/commit/af3498764a948d5f159eb31f181b858ada3dbae9))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.2 to 0.3.3
    * oxabl_index bumped from 5.0.1 to 5.0.2
    * oxabl_pipeline bumped from 3.4.0 to 3.4.1
    * oxabl_semantic bumped from 5.0.1 to 5.0.2

## [0.2.2](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.2.1...oxabl_build-v0.2.2) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.1 to 0.3.2
    * oxabl_index bumped from 5.0.0 to 5.0.1
    * oxabl_pipeline bumped from 3.3.1 to 3.4.0
    * oxabl_semantic bumped from 5.0.0 to 5.0.1
    * oxabl_workspace bumped from 3.3.0 to 3.4.0

## [0.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.2.0...oxabl_build-v0.2.1) (2026-11-10)


### Bug Fixes

* **build:** show the skips that need no environment in a plan without --probe ([dcb376c](https://github.com/oxabl-project/oxabl/commit/dcb376c09dc449529303c8d9a28defd4839c8ba8))


### Performance Improvements

* **build:** keep store writes and cache copies off the dispatch thread ([dd1a048](https://github.com/oxabl-project/oxabl/commit/dd1a0484d181ffcd0b696b92f684b67e00626edf))
* **build:** share the $DLC hash phase across the workers and time the setup phases ([8863457](https://github.com/oxabl-project/oxabl/commit/88634579a50f54dd0256ff876f47b998c86bd678))
* **build:** share the $DLC hash phase across the workers; the plan without --probe shows path-only skips ([020b852](https://github.com/oxabl-project/oxabl/commit/020b8522af5b166c116bb4b5a330c67f93db2d6a))
* **build:** store writes and cache uploads leave the coordinator thread ([b2717a2](https://github.com/oxabl-project/oxabl/commit/b2717a2f68d5a45276a178bdc01a1a57526cdee9))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.0 to 0.3.1
    * oxabl_index bumped from 4.0.0 to 5.0.0
    * oxabl_pipeline bumped from 3.3.0 to 3.3.1
    * oxabl_semantic bumped from 4.0.0 to 5.0.0

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.1.0...oxabl_build-v0.2.0) (2026-11-06)


### Features

* **build-remote:** add the remote cache of oxabl build behind the remote-cache feature ([08d47d4](https://github.com/oxabl-project/oxabl/commit/08d47d4da400855284038dc04e4cc4e0b0a478ae))
* **build:** add compile keys, keyability and keys in oxabl build --plan --probe ([09c3c11](https://github.com/oxabl-project/oxabl/commit/09c3c114819cce5e45082aaf29722c4e7eeeeea0))
* **build:** add oxabl build --plan --since, --json and the plan parity script ([2aaff6b](https://github.com/oxabl-project/oxabl/commit/2aaff6b51858513cd597a2440ad707afa8eb488f))
* **build:** add oxabl_build, the graph store, the incremental refresh and the planner ([bbc0b54](https://github.com/oxabl-project/oxabl/commit/bbc0b544a72596cd8bc856be3956a4bf823054f3))
* **build:** add the AVM worker pool, the OXW1 worker protocol and the compile environment ([4177873](https://github.com/oxabl-project/oxabl/commit/4177873e8d17ef69eaafd288e9720602934075aa))
* **build:** an observed closure holds every workspace class and compiles after the class units ([2f77a74](https://github.com/oxabl-project/oxabl/commit/2f77a7416babe4e17716a1980678d1529fb31725))
* **build:** AVM worker pool, worker protocol and oxabl build --probe ([4b7ad93](https://github.com/oxabl-project/oxabl/commit/4b7ad93710b546e55c4b7c47c81ca15940cc7c05))
* **build:** compile keys, keyability and keys in oxabl build --plan --probe ([00ccdee](https://github.com/oxabl-project/oxabl/commit/00ccdee0a3985b9cb83dd486bdf1f3095fad08b6))
* **build:** compile units in dependency order with oxabl build ([5e41320](https://github.com/oxabl-project/oxabl/commit/5e41320e59d6914b6f16c96276f59f323698464f))
* **build:** compile units in dependency order with oxabl build ([7252935](https://github.com/oxabl-project/oxabl/commit/7252935c559d34df6403d260e6c3d32f1726791f))
* **build:** config overlay, effective config, and the wrapper guide ([df21e74](https://github.com/oxabl-project/oxabl/commit/df21e74656c08b87ee18828621f65e49e435b5f1))
* **build:** fetch from and push to an oxabl-cache server ([9bcd642](https://github.com/oxabl-project/oxabl/commit/9bcd6425c519d6e9e3ce94075b9ad5fcc4f24494))
* **build:** graph store, incremental refresh and oxabl build --plan ([50d3004](https://github.com/oxabl-project/oxabl/commit/50d3004216da610003c27a3a1430bdb97fdfcbe3))
* **build:** key a unit that oxabl cannot read by the closure its compiler read ([680c8f9](https://github.com/oxabl-project/oxabl/commit/680c8f908ed3c731139698dc277e58ee0f553835))
* **build:** key a unit that oxabl cannot read by the closure its compiler read ([43e7178](https://github.com/oxabl-project/oxabl/commit/43e71787e57665d850a43173fc3274c9ad724104))
* **build:** merge an overlay over oxabl.toml and print the effective configuration ([5d26d87](https://github.com/oxabl-project/oxabl/commit/5d26d877d70be0423690310fa05442d8405367f3))
* **build:** oxabl build --plan --since, --json and a parity script ([80e7008](https://github.com/oxabl-project/oxabl/commit/80e7008f4cc3199fe36ffc68b469b4543a170664))
* **build:** verify compile results and cache them in a local cache ([f87a7b0](https://github.com/oxabl-project/oxabl/commit/f87a7b04a2784c79dc74f621e993b3ec49b10f06))
* **build:** verify compile results and cache them in a local cache ([61ba98e](https://github.com/oxabl-project/oxabl/commit/61ba98e6b856bdc08bb5814bf09c090a9ca15010))


### Bug Fixes

* **build:** a &gt; inside an XREF-XML attribute value does not end the element ([3874bf3](https://github.com/oxabl-project/oxabl/commit/3874bf3db908cfc82ee636f45e189dfd03fae130))
* **build:** a &gt; inside an XREF-XML attribute value does not end the element ([ae5fbe6](https://github.com/oxabl-project/oxabl/commit/ae5fbe65ca2a05e99e4fc441d11a8a8dbd6385e5))
* **build:** a slow install never loses the answers of a remote fetch ([5513406](https://github.com/oxabl-project/oxabl/commit/5513406f15845f71830b324d0da7ba97dd1fa31c))
* **build:** compile every unit that has no result when a build follows a plan ([ad1c3c4](https://github.com/oxabl-project/oxabl/commit/ad1c3c42e2c73fd071b86f0753b519938c344d3d))
* **build:** derive the class name of a unit from its compile name ([e8326a3](https://github.com/oxabl-project/oxabl/commit/e8326a39bef776ea6c669ed7beedddea17d162dd))
* **build:** encrypted source never gets an observed closure ([896562f](https://github.com/oxabl-project/oxabl/commit/896562fc9ddb1b0b92fe64c13e40694515af4c2f))
* **build:** encrypted source never gets an observed closure ([7dc9c5d](https://github.com/oxabl-project/oxabl/commit/7dc9c5ddddc1e0cce7c22f4b8b372b3cd1ba11e8))
* **build:** find a class statement after a preprocessor directive ([5d177f5](https://github.com/oxabl-project/oxabl/commit/5d177f57f3bd1973fa1b1b0121daf831310adeb4))
* **build:** find a class statement after a preprocessor directive ([0eb583b](https://github.com/oxabl-project/oxabl/commit/0eb583b0083653fc0495acc7b8e068272926a8a8)), closes [#286](https://github.com/oxabl-project/oxabl/issues/286)
* **build:** hand out no job while a completion is unhandled, and queue jobs that become ready together at once ([60a95ae](https://github.com/oxabl-project/oxabl/commit/60a95ae8188a1f7427d1f36634060b451a9b31b1))
* **build:** hash the running executable into the analysis identity ([805e34f](https://github.com/oxabl-project/oxabl/commit/805e34f0e5bdc8f5aa7931b08e2c0eb0876237d4))
* **build:** hash the running executable into the analysis identity ([5e5ad60](https://github.com/oxabl-project/oxabl/commit/5e5ad60ffff860ff10ce08eb46f74fc67fa8dfbf))
* **build:** judge an include in its includer's context for K1 ([4e38a81](https://github.com/oxabl-project/oxabl/commit/4e38a81644610c34171701ce27aa9517c7435cc9))
* **build:** keep the dot of the stage path for XREF files and give every failed unit a reason ([92d1ec6](https://github.com/oxabl-project/oxabl/commit/92d1ec63a52f48eaec1a76ec5147ec96ca2488d9))
* **build:** queue the ready jobs before any worker can take one ([59b349b](https://github.com/oxabl-project/oxabl/commit/59b349b08197fd39c644f9a9e1d956dd60136475))
* **build:** report keys the remote client left without an answer ([8341645](https://github.com/oxabl-project/oxabl/commit/834164579efed04cf38f92df78d4f37dce5b1426))
* **build:** say first that an encrypted unit looks encrypted ([fa0c937](https://github.com/oxabl-project/oxabl/commit/fa0c9379f36a359fbaf010f6e72b4ee3836903ea))
* **build:** say first that an encrypted unit looks encrypted ([9756700](https://github.com/oxabl-project/oxabl/commit/9756700d8bd72d1202e22777df305e3e920c3768))
* **build:** take a class name from its compile name when the CLASS statement does not spell it ([1e709e6](https://github.com/oxabl-project/oxabl/commit/1e709e6ab0afaac39032021ec77817c972556c13))


### Performance Improvements

* **build:** promote fetched sets in batches and fill the local cache off the fetch thread ([1c772f3](https://github.com/oxabl-project/oxabl/commit/1c772f3ccf8690eaa34e3c1ae61746da09be1b1f))
* **build:** promote fetched sets in batches and fill the local cache off the fetch thread ([0d544a3](https://github.com/oxabl-project/oxabl/commit/0d544a3fe084e82addfd9c8ec2fc9a1b304438b9))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_effects bumped from 0.2.2 to 0.3.0
    * oxabl_index bumped from 3.1.0 to 4.0.0
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_pipeline bumped from 3.2.0 to 3.3.0
    * oxabl_semantic bumped from 3.0.2 to 4.0.0
    * oxabl_workspace bumped from 3.2.0 to 3.3.0
