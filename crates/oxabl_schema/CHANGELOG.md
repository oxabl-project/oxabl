# Changelog

## [0.10.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.9.0...oxabl_schema-v0.10.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* **lint:** code that builds `StatementKind::Class` or `StatementKind::Interface`, or matches them without `..`, must name the new fields.
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003)) ([403c6b6](https://github.com/oxabl-project/oxabl/commit/403c6b6ead0231c4a55a595fe6fc78bfa6d683bc))
* **lint:** flow rules, hints on findings, and exact counts on routine lenses ([#972](https://github.com/oxabl-project/oxabl/issues/972)) ([23b218c](https://github.com/oxabl-project/oxabl/commit/23b218c792e0022516747bbd0b97b9a8236e3313))
* **lint:** report ABL that compiles and then gives a wrong result, hangs or fails ([#994](https://github.com/oxabl-project/oxabl/issues/994)) ([451399b](https://github.com/oxabl-project/oxabl/commit/451399ba954efa9eb256d987e24c8b5668473b21))
* **parser:** model OPEN QUERY, and publish without a third test run ([#992](https://github.com/oxabl-project/oxabl/issues/992)) ([5479bfe](https://github.com/oxabl-project/oxabl/commit/5479bfe907d6184652c33e241c0b0a88be111e59))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988)) ([2787899](https://github.com/oxabl-project/oxabl/commit/278789937c7b20ed893b118526b6d8ae36a690de))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945)) ([0feab92](https://github.com/oxabl-project/oxabl/commit/0feab92b20d63c7e3a3923eae0a7703243408fae))


### Bug Fixes

* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))
* read nested references, unseen qualifiers and the fields that forms name ([#964](https://github.com/oxabl-project/oxabl/issues/964)) ([b4049e0](https://github.com/oxabl-project/oxabl/commit/b4049e06f5b718dade836bd3814bc8c63c3ca06a))


### Performance Improvements

* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0

## [0.9.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.8.3...oxabl_schema-v0.9.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **deps:** move to string_cache 0.11, which keeps pointer provenance ([#941](https://github.com/oxabl-project/oxabl/issues/941))
* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.
* **schema:** oxabl check lints the configured .df files under its path and a .df file named on the command line, so a project with such a file can get new findings and a new exit code. The daemon contract goes from 8 to 9.
* **schema:** workspaces that list delta .df files see the folded schema, and SchemaLoader::load_file_alone is replaced by load_file_after.

### Features

* **schema:** .df files as a language, the .df rules and the schema tree from the daemon ([#908](https://github.com/oxabl-project/oxabl/issues/908)) ([40c7494](https://github.com/oxabl-project/oxabl/commit/40c7494f1e9c5b5cbe8070d343e96aac555ac2fd))
* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))
* **schema:** lossless .df tree, schema values and the first schema-aware code rules ([#906](https://github.com/oxabl-project/oxabl/issues/906)) ([0666138](https://github.com/oxabl-project/oxabl/commit/06661380f3dd6434ab72ea0e9ac46f923ac5fdfb))


### Bug Fixes

* **deps:** move to string_cache 0.11, which keeps pointer provenance ([#941](https://github.com/oxabl-project/oxabl/issues/941)) ([421b180](https://github.com/oxabl-project/oxabl/commit/421b1802ec24f4f382383e1c612458c7370df945))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_workspace bumped from 6.1.0 to 7.0.0

## [0.8.3](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.8.2...oxabl_schema-v0.8.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 6.0.1 to 6.1.0

## [0.8.2](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.8.1...oxabl_schema-v0.8.2) (2026-12-06)


### Bug Fixes

* **lint:** keep LINT0002 and LINT0006 silent for a name that a skipped &IF branch reads ([#564](https://github.com/oxabl-project/oxabl/issues/564)) ([#886](https://github.com/oxabl-project/oxabl/issues/886)) ([c218a45](https://github.com/oxabl-project/oxabl/commit/c218a458e634e6b1e43e8a1ae23aae8585f7a698))
* release blockers in format, lint, completion, references and the subtype index ([#882](https://github.com/oxabl-project/oxabl/issues/882)) ([1198e8d](https://github.com/oxabl-project/oxabl/commit/1198e8d799d13a38503c2d6d4108b55e160b00ce))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_workspace bumped from 6.0.0 to 6.0.1

## [0.8.1](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.8.0...oxabl_schema-v0.8.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_workspace bumped from 5.0.0 to 6.0.0

## [0.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.7.0...oxabl_schema-v0.8.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.6.2...oxabl_schema-v0.7.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
    * oxabl_workspace bumped from 3.8.0 to 4.0.0

## [0.6.2](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.6.1...oxabl_schema-v0.6.2) (2026-11-27)


### Performance Improvements

* **daemon:** analyse only the changed files in the workspace pass after an edit ([#594](https://github.com/oxabl-project/oxabl/issues/594)) ([cc5ca85](https://github.com/oxabl-project/oxabl/commit/cc5ca85f471f25bc426a56ab5e645b99fe75c5d6))
* **schema:** cache the loaded schema between runs and parse .df words without strings ([#590](https://github.com/oxabl-project/oxabl/issues/590)) ([03b035a](https://github.com/oxabl-project/oxabl/commit/03b035ae384c95a461a33cfacf9017f5bb881d6b))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_workspace bumped from 3.7.1 to 3.8.0

## [0.6.1](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.6.0...oxabl_schema-v0.6.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
    * oxabl_workspace bumped from 3.7.0 to 3.7.1

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.5.0...oxabl_schema-v0.6.0) (2026-11-24)


### Features

* **lsp:** schema browser for the configured .df files ([09e1661](https://github.com/oxabl-project/oxabl/commit/09e166179a76347d56d8e9b173d9e62f8e4865fb))


### Bug Fixes

* **effects:** LIKE temp-tables keep their inherited indexes ([04d70de](https://github.com/oxabl-project/oxabl/commit/04d70de485ec5367caeb3442eae858e21c56783a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
    * oxabl_workspace bumped from 3.6.2 to 3.7.0

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.4.7...oxabl_schema-v0.5.0) (2026-11-23)


### Features

* **lsp:** go to definition and document links ([9a89c3d](https://github.com/oxabl-project/oxabl/commit/9a89c3d344cee9ac558d7a9218565496066da4d0))
* **lsp:** go to definition and document links ([1df981d](https://github.com/oxabl-project/oxabl/commit/1df981dfba85c1ffadd26219b36e402a881ef6ca)), closes [#407](https://github.com/oxabl-project/oxabl/issues/407) [#408](https://github.com/oxabl-project/oxabl/issues/408)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
    * oxabl_workspace bumped from 3.6.1 to 3.6.2

## [0.4.7](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.4.6...oxabl_schema-v0.4.7) (2026-11-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
    * oxabl_workspace bumped from 3.6.0 to 3.6.1

## [0.4.6](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.4.5...oxabl_schema-v0.4.6) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.5.0 to 3.6.0

## [0.4.5](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.4.4...oxabl_schema-v0.4.5) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.4.0 to 3.5.0

## [0.4.4](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.4.3...oxabl_schema-v0.4.4) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.3.0 to 3.4.0

## [0.4.3](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.4.2...oxabl_schema-v0.4.3) (2026-11-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_workspace bumped from 3.2.0 to 3.3.0

## [0.4.2](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.4.1...oxabl_schema-v0.4.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.1.0 to 3.2.0

## [0.4.1](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.4.0...oxabl_schema-v0.4.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.0.0 to 3.1.0

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.3.1...oxabl_schema-v0.4.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **parser:** oxabl_lexer::Kind adds the Stop variant. Exhaustive matches must handle it.
* **schema:** `ParseOutcome` has a new public `sequences` field.

### Features

* **nulls:** NL004 nullable-db-field ([7515ae3](https://github.com/oxabl-project/oxabl/commit/7515ae326c0326fd984cc5b61e8a33e49d38e772))
* **schema:** parse ADD SEQUENCE and expose sequences on Schema ([b0555f9](https://github.com/oxabl-project/oxabl/commit/b0555f9c8a44b15865a2d5e0a3729ec1725c87be)), closes [#185](https://github.com/oxabl-project/oxabl/issues/185)
* **schema:** tell an unknown INITIAL from a quoted question mark ([b30c0e6](https://github.com/oxabl-project/oxabl/commit/b30c0e6815521936c2810f080720cccb82f87d0a))
* **semantic:** resolve abbreviated schema table names ([4a6a265](https://github.com/oxabl-project/oxabl/commit/4a6a26530ca683521f958d4270f0fe8eddd9e6eb))


### Bug Fixes

* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **parser:** handle STOP, comments between statement keywords, and bare metaschema fields ([a2b093b](https://github.com/oxabl-project/oxabl/commit/a2b093b74998b49260470fac9a4a25d23d3aef39))
* sweep of 25 open parser, semantic, lint and schema issues ([f01fcce](https://github.com/oxabl-project/oxabl/commit/f01fcce408f13c4c20050f712a683435b57a4a46))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
    * oxabl_workspace bumped from 2.0.0 to 3.0.0

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.3.0...oxabl_schema-v0.3.1) (2026-10-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 1.0.0 to 2.0.0
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_lexer bumped from 1.0.1 to 1.0.2
    * oxabl_workspace bumped from 1.0.3 to 2.0.0

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.2.3...oxabl_schema-v0.3.0) (2026-09-21)


### Features

* **schema:** ship the OpenEdge metaschema so `_file` and friends resolve ([#189](https://github.com/oxabl-project/oxabl/issues/189)) ([0367b60](https://github.com/oxabl-project/oxabl/commit/0367b608273df8e20bb6c89495e27f23d8e50da2)), closes [#151](https://github.com/oxabl-project/oxabl/issues/151)

## [0.2.3](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.2.2...oxabl_schema-v0.2.3) (2026-09-21)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 1.0.2 to 1.0.3

## [0.2.2](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.2.1...oxabl_schema-v0.2.2) (2026-08-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 1.0.1 to 1.0.2

## [0.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.2.0...oxabl_schema-v0.2.1) (2026-08-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.0.0 to 1.1.0
    * oxabl_lexer bumped from 1.0.0 to 1.0.1
    * oxabl_workspace bumped from 1.0.0 to 1.0.1

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.1.0...oxabl_schema-v0.2.0) (2026-08-04)


### Features

* **api:** analyze() convenience, AnalyzeOptions, and schema conveniences ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#115](https://github.com/oxabl-project/oxabl/issues/115)) ([3b4dd6e](https://github.com/oxabl-project/oxabl/commit/3b4dd6ec3e72a246019f2099c383b6a11350a15f))
* **oxabl_schema:** add .df parser and Schema loader (Phase 2) ([52ef860](https://github.com/oxabl-project/oxabl/commit/52ef860c853a60e544cafbf057574efe340cff74))
* **oxabl_schema:** add .df parser and Schema loader (Phase 2) ([3e22f9e](https://github.com/oxabl-project/oxabl/commit/3e22f9e08a071648b1d4f4dd2e17b0196882e7c7))
* schema-backed symbol resolution for single-file field validation ([91d6097](https://github.com/oxabl-project/oxabl/commit/91d6097ed888c10d9f4c268d93bc5225bd72c055))


### Bug Fixes

* resolve PR [#140](https://github.com/oxabl-project/oxabl/issues/140) review findings ([#141](https://github.com/oxabl-project/oxabl/issues/141)) ([dd0849e](https://github.com/oxabl-project/oxabl/commit/dd0849ea72d38ee68c404af1d2414b093ef64459))
* **semantic:** resolve unambiguous abbreviated field references ([#82](https://github.com/oxabl-project/oxabl/issues/82)) ([#84](https://github.com/oxabl-project/oxabl/issues/84)) ([f3a340c](https://github.com/oxabl-project/oxabl/commit/f3a340c44bcb3941bfbf02f86ab4459509a43bf1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 0.5.0 to 1.0.0
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_lexer bumped from 0.4.1 to 1.0.0
    * oxabl_workspace bumped from 0.4.0 to 1.0.0
