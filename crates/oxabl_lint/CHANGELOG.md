# Changelog

## [11.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v10.0.0...oxabl_lint-v11.0.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* **lint:** code that builds `StatementKind::Class` or `StatementKind::Interface`, or matches them without `..`, must name the new fields.
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **builtin:** built-in classes from a reflected catalog ([#872](https://github.com/oxabl-project/oxabl/issues/872)) ([3e4f393](https://github.com/oxabl-project/oxabl/commit/3e4f393a86942b21abb32f7214dac9b99161c9e8))
* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003)) ([403c6b6](https://github.com/oxabl-project/oxabl/commit/403c6b6ead0231c4a55a595fe6fc78bfa6d683bc))
* **lint:** classify sensitive database fields, and report where they leave the program ([#974](https://github.com/oxabl-project/oxabl/issues/974)) ([411eafc](https://github.com/oxabl-project/oxabl/commit/411eafc5d003dea6cf01a6b4968453fd18f2c97d))
* **lint:** find more true lock, handle and loop defects in the strict rules ([#961](https://github.com/oxabl-project/oxabl/issues/961)) ([42dd205](https://github.com/oxabl-project/oxabl/commit/42dd205726304c8d9e75b1b85fa68cec3ea0831b))
* **lint:** flow rules, hints on findings, and exact counts on routine lenses ([#972](https://github.com/oxabl-project/oxabl/issues/972)) ([23b218c](https://github.com/oxabl-project/oxabl/commit/23b218c792e0022516747bbd0b97b9a8236e3313))
* **lint:** report ABL that compiles and then gives a wrong result, hangs or fails ([#994](https://github.com/oxabl-project/oxabl/issues/994)) ([451399b](https://github.com/oxabl-project/oxabl/commit/451399ba954efa9eb256d987e24c8b5668473b21))
* **lint:** report unsafe database writes and broken class contracts ([#971](https://github.com/oxabl-project/oxabl/issues/971)) ([09121a3](https://github.com/oxabl-project/oxabl/commit/09121a352e32ee53519985529f59b921a7b06c8b))
* **parser:** model OPEN QUERY, and publish without a third test run ([#992](https://github.com/oxabl-project/oxabl/issues/992)) ([5479bfe](https://github.com/oxabl-project/oxabl/commit/5479bfe907d6184652c33e241c0b0a88be111e59))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988)) ([2787899](https://github.com/oxabl-project/oxabl/commit/278789937c7b20ed893b118526b6d8ae36a690de))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997)) ([a01e209](https://github.com/oxabl-project/oxabl/commit/a01e209baafbe64448ea85a0eeb08f6da97728f6))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945)) ([0feab92](https://github.com/oxabl-project/oxabl/commit/0feab92b20d63c7e3a3923eae0a7703243408fae))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987)) ([853adcf](https://github.com/oxabl-project/oxabl/commit/853adcf1a473e244e4c3c980239d8ea62a8e15e7))


### Bug Fixes

* judge class names in headers and operands, and members of WinForms controls ([#963](https://github.com/oxabl-project/oxabl/issues/963)) ([216dd87](https://github.com/oxabl-project/oxabl/commit/216dd878b10a7c2ab4072166e56858543f046a9d))
* **parser:** accept more forms, end a token slice, refuse a misplaced colon ([#950](https://github.com/oxabl-project/oxabl/issues/950)) ([c841bd4](https://github.com/oxabl-project/oxabl/commit/c841bd466f09aa5aa00597b5c1cf39b30475cef0))
* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))
* **schema:** find every statement that names a table, and read db.table as a record ([#960](https://github.com/oxabl-project/oxabl/issues/960)) ([be1ef9e](https://github.com/oxabl-project/oxabl/commit/be1ef9e3a117288ccfff33769729e49914efc329))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))
* take back the slowdown of the new rules, and compare benchmarks before a merge ([#978](https://github.com/oxabl-project/oxabl/issues/978)) ([d0a88c9](https://github.com/oxabl-project/oxabl/commit/d0a88c9879666405e983a37869e30c407bf1503e))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_effects bumped from 0.6.0 to 0.7.0
    * oxabl_flow bumped from 0.7.4 to 0.8.0
    * oxabl_handles bumped from 0.5.4 to 0.6.0
    * oxabl_index bumped from 11.0.0 to 12.0.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_nulls bumped from 0.6.0 to 0.7.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_scope bumped from 0.6.0 to 0.7.0
    * oxabl_semantic bumped from 11.0.0 to 12.0.0
  * dev-dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_index bumped from 11.0.0 to 12.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_preprocessor bumped from 0.12.4 to 0.13.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0

## [10.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v9.0.3...oxabl_lint-v10.0.0) (2026-12-19)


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
* **lint:** the transaction, lock and access rules stay silent on a lost include and an unread base class ([#918](https://github.com/oxabl-project/oxabl/issues/918)) ([c45fe98](https://github.com/oxabl-project/oxabl/commit/c45fe98ff07510c4ec887dd33ef01dc7b749d790))
* **parser:** accept seven legal ABL forms that the parser rejected ([#925](https://github.com/oxabl-project/oxabl/issues/925)) ([0ecb64a](https://github.com/oxabl-project/oxabl/commit/0ecb64a67fec131c8afea9cdea0ca62eaa518b4c))


### Performance Improvements

* undo the lint, schema-hash and check regressions since 10.1.0 ([#939](https://github.com/oxabl-project/oxabl/issues/939)) ([ebc6edc](https://github.com/oxabl-project/oxabl/commit/ebc6edc611a59a4e5449d040da11d82fa95ba4bb))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_effects bumped from 0.5.3 to 0.6.0
    * oxabl_flow bumped from 0.7.3 to 0.7.4
    * oxabl_handles bumped from 0.5.3 to 0.5.4
    * oxabl_index bumped from 10.0.2 to 11.0.0
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_nulls bumped from 0.5.3 to 0.6.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0
    * oxabl_scope bumped from 0.5.3 to 0.6.0
    * oxabl_semantic bumped from 10.0.2 to 11.0.0
  * dev-dependencies
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_index bumped from 10.0.2 to 11.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0
    * oxabl_parser bumped from 8.0.3 to 9.0.0
    * oxabl_preprocessor bumped from 0.12.3 to 0.12.4
    * oxabl_workspace bumped from 6.1.0 to 7.0.0

## [9.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v9.0.2...oxabl_lint-v9.0.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.5.2 to 0.5.3
    * oxabl_flow bumped from 0.7.2 to 0.7.3
    * oxabl_handles bumped from 0.5.2 to 0.5.3
    * oxabl_index bumped from 10.0.1 to 10.0.2
    * oxabl_nulls bumped from 0.5.2 to 0.5.3
    * oxabl_scope bumped from 0.5.2 to 0.5.3
    * oxabl_semantic bumped from 10.0.1 to 10.0.2
  * dev-dependencies
    * oxabl_index bumped from 10.0.1 to 10.0.2
    * oxabl_schema bumped from 0.8.2 to 0.8.3
    * oxabl_parser bumped from 8.0.2 to 8.0.3
    * oxabl_preprocessor bumped from 0.12.2 to 0.12.3
    * oxabl_workspace bumped from 6.0.1 to 6.1.0

## [9.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v9.0.1...oxabl_lint-v9.0.2) (2026-12-06)


### Bug Fixes

* **lint:** keep LINT0002 and LINT0006 silent for a name that a skipped &IF branch reads ([#564](https://github.com/oxabl-project/oxabl/issues/564)) ([#886](https://github.com/oxabl-project/oxabl/issues/886)) ([c218a45](https://github.com/oxabl-project/oxabl/commit/c218a458e634e6b1e43e8a1ae23aae8585f7a698))
* release blockers in format, lint, completion, references and the subtype index ([#882](https://github.com/oxabl-project/oxabl/issues/882)) ([1198e8d](https://github.com/oxabl-project/oxabl/commit/1198e8d799d13a38503c2d6d4108b55e160b00ce))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_effects bumped from 0.5.1 to 0.5.2
    * oxabl_flow bumped from 0.7.1 to 0.7.2
    * oxabl_handles bumped from 0.5.1 to 0.5.2
    * oxabl_index bumped from 10.0.0 to 10.0.1
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_nulls bumped from 0.5.1 to 0.5.2
    * oxabl_scope bumped from 0.5.1 to 0.5.2
    * oxabl_semantic bumped from 10.0.0 to 10.0.1
  * dev-dependencies
    * oxabl_index bumped from 10.0.0 to 10.0.1
    * oxabl_schema bumped from 0.8.1 to 0.8.2
    * oxabl_parser bumped from 8.0.1 to 8.0.2
    * oxabl_preprocessor bumped from 0.12.1 to 0.12.2
    * oxabl_workspace bumped from 6.0.0 to 6.0.1

## [9.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v9.0.0...oxabl_lint-v9.0.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_effects bumped from 0.5.0 to 0.5.1
    * oxabl_flow bumped from 0.7.0 to 0.7.1
    * oxabl_handles bumped from 0.5.0 to 0.5.1
    * oxabl_index bumped from 9.0.0 to 10.0.0
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_nulls bumped from 0.5.0 to 0.5.1
    * oxabl_scope bumped from 0.5.0 to 0.5.1
    * oxabl_semantic bumped from 9.0.0 to 10.0.0
  * dev-dependencies
    * oxabl_index bumped from 9.0.0 to 10.0.0
    * oxabl_schema bumped from 0.8.0 to 0.8.1
    * oxabl_parser bumped from 8.0.0 to 8.0.1
    * oxabl_preprocessor bumped from 0.12.0 to 0.12.1
    * oxabl_workspace bumped from 5.0.0 to 6.0.0

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v8.0.0...oxabl_lint-v9.0.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lint:** report a method or function that can end without RETURN ([#674](https://github.com/oxabl-project/oxabl/issues/674)) ([e2f0381](https://github.com/oxabl-project/oxabl/commit/e2f03817122d3468cdfec7fe005a03f3755e83ce))


### Bug Fixes

* **parser:** read the record phrase options as the compiler does ([#675](https://github.com/oxabl-project/oxabl/issues/675)) ([6687ea3](https://github.com/oxabl-project/oxabl/commit/6687ea3d2501cade4e27be793cf9490447acf765))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** make Expression Copy and intern names in a hash table of ids ([#643](https://github.com/oxabl-project/oxabl/issues/643)) ([b89fe4b](https://github.com/oxabl-project/oxabl/commit/b89fe4b0b97dabfac0172448a8c2cc181d700f0e))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **build:** cut dev debuginfo and merge integration test binaries ([#652](https://github.com/oxabl-project/oxabl/issues/652)) ([0842ecd](https://github.com/oxabl-project/oxabl/commit/0842ecdf704d93ca96c196398912e3c1b761a12e))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649)) ([ee0bbc3](https://github.com/oxabl-project/oxabl/commit/ee0bbc316e17d84fdf38b45f2b4dfdcace6c0caf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_effects bumped from 0.4.0 to 0.5.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_handles bumped from 0.4.0 to 0.5.0
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_nulls bumped from 0.4.0 to 0.5.0
    * oxabl_scope bumped from 0.4.0 to 0.5.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
  * dev-dependencies
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_preprocessor bumped from 0.11.0 to 0.12.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0

## [8.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v7.0.0...oxabl_lint-v8.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_effects bumped from 0.3.11 to 0.4.0
    * oxabl_flow bumped from 0.5.2 to 0.6.0
    * oxabl_handles bumped from 0.3.2 to 0.4.0
    * oxabl_index bumped from 7.0.0 to 8.0.0
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
    * oxabl_nulls bumped from 0.3.2 to 0.4.0
    * oxabl_scope bumped from 0.3.2 to 0.4.0
    * oxabl_semantic bumped from 7.0.0 to 8.0.0
  * dev-dependencies
    * oxabl_index bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0
    * oxabl_parser bumped from 6.0.0 to 7.0.0
    * oxabl_preprocessor bumped from 0.10.0 to 0.11.0
    * oxabl_workspace bumped from 3.8.0 to 4.0.0

## [7.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v6.0.1...oxabl_lint-v7.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **semantic:** Scope::kind, parent and owner_node are methods, not fields.
* **parser:** a CREATE whose tail does not parse leaves a parse error

### Features

* **semantic:** type member access and method calls on user classes ([fdf97e3](https://github.com/oxabl-project/oxabl/commit/fdf97e3a89b59c6d3481bd227ecf43557e290f81))


### Bug Fixes

* **lsp:** an edit no longer waits for a running diagnostics analysis ([#609](https://github.com/oxabl-project/oxabl/issues/609)) ([5a5e83f](https://github.com/oxabl-project/oxabl/commit/5a5e83f26c7f9051de5a62b1e69956fcbad39b24))
* **parser:** a CREATE whose tail does not parse leaves a parse error ([068cfa8](https://github.com/oxabl-project/oxabl/commit/068cfa830a0d911686cca9069d83e85bc678288f))


### Performance Improvements

* **semantic:** find the scope of a statement in a table, and shrink a scope to 48 bytes ([#584](https://github.com/oxabl-project/oxabl/issues/584)) ([258f393](https://github.com/oxabl-project/oxabl/commit/258f393c9f582c77eeb3a4c38defe87a963b2339))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_effects bumped from 0.3.10 to 0.3.11
    * oxabl_flow bumped from 0.5.1 to 0.5.2
    * oxabl_handles bumped from 0.3.1 to 0.3.2
    * oxabl_index bumped from 6.0.1 to 7.0.0
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_nulls bumped from 0.3.1 to 0.3.2
    * oxabl_scope bumped from 0.3.1 to 0.3.2
    * oxabl_semantic bumped from 6.0.1 to 7.0.0
  * dev-dependencies
    * oxabl_index bumped from 6.0.1 to 7.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2
    * oxabl_parser bumped from 5.0.1 to 6.0.0
    * oxabl_preprocessor bumped from 0.9.1 to 0.10.0
    * oxabl_workspace bumped from 3.7.1 to 3.8.0

## [6.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v6.0.0...oxabl_lint-v6.0.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_effects bumped from 0.3.9 to 0.3.10
    * oxabl_flow bumped from 0.5.0 to 0.5.1
    * oxabl_handles bumped from 0.3.0 to 0.3.1
    * oxabl_index bumped from 6.0.0 to 6.0.1
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
    * oxabl_nulls bumped from 0.3.0 to 0.3.1
    * oxabl_scope bumped from 0.3.0 to 0.3.1
    * oxabl_semantic bumped from 6.0.0 to 6.0.1
  * dev-dependencies
    * oxabl_index bumped from 6.0.0 to 6.0.1
    * oxabl_schema bumped from 0.6.0 to 0.6.1
    * oxabl_parser bumped from 5.0.0 to 5.0.1
    * oxabl_preprocessor bumped from 0.9.0 to 0.9.1
    * oxabl_workspace bumped from 3.7.0 to 3.7.1

## [6.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v5.1.1...oxabl_lint-v6.0.0) (2026-11-24)


### ⚠ BREAKING CHANGES

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB
* **semantic:** stop SEM0001 false duplicates

### Features

* **lsp:** inlay hints for locks, index, buffer scope and transactions ([5358467](https://github.com/oxabl-project/oxabl/commit/535846717f49af4de07e31280201cd7f76de8cbd))
* **lsp:** related locations on unknown-value and handle-leak diagnostics ([2bd42ec](https://github.com/oxabl-project/oxabl/commit/2bd42ec174d6051e58327e78277516accbdb172b))
* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB ([8e14ef7](https://github.com/oxabl-project/oxabl/commit/8e14ef72ecfac9f8e8d32b62ad5f5aba847158eb))


### Bug Fixes

* **lint:** CL004 skips an optional RUN ... IN THIS-PROCEDURE NO-ERROR probe ([36c2e2c](https://github.com/oxabl-project/oxabl/commit/36c2e2c59f1a9cbf4b05247e5695b034e88a024f))
* **lint:** judge HD005 in an include by the roots of the same run ([2291b21](https://github.com/oxabl-project/oxabl/commit/2291b216ba8f57167689a59f8df8449a4ffe07c0))
* **lint:** read date constants as DATE, accept converted INITIAL constants, and place LINT0004 findings ([1baf226](https://github.com/oxabl-project/oxabl/commit/1baf226acce5ae3a89372a1b45835e3f28b9776b))
* **scope:** the effects of a statement on an inherited buffer or temp-table are attributed ([c27d9e2](https://github.com/oxabl-project/oxabl/commit/c27d9e2c3663a7226f33bbc5ee92398a90f4a3dc))
* **semantic:** block definitions bind to the routine; record names need no schema ([c45acc6](https://github.com/oxabl-project/oxabl/commit/c45acc640dacda664d39c79cd2bf63d9eeee44d7))
* **semantic:** stop SEM0001 false duplicates ([619d300](https://github.com/oxabl-project/oxabl/commit/619d300863efacc54cdc85b36a4d853ec032beaf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_effects bumped from 0.3.8 to 0.3.9
    * oxabl_flow bumped from 0.4.1 to 0.5.0
    * oxabl_handles bumped from 0.2.10 to 0.3.0
    * oxabl_index bumped from 5.3.0 to 6.0.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
    * oxabl_nulls bumped from 0.2.10 to 0.3.0
    * oxabl_scope bumped from 0.2.10 to 0.3.0
    * oxabl_semantic bumped from 5.2.0 to 6.0.0
  * dev-dependencies
    * oxabl_index bumped from 5.3.0 to 6.0.0
    * oxabl_schema bumped from 0.5.0 to 0.6.0
    * oxabl_parser bumped from 4.1.1 to 5.0.0
    * oxabl_preprocessor bumped from 0.8.3 to 0.9.0
    * oxabl_workspace bumped from 3.6.2 to 3.7.0

## [5.1.1](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v5.1.0...oxabl_lint-v5.1.1) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_effects bumped from 0.3.7 to 0.3.8
    * oxabl_flow bumped from 0.4.0 to 0.4.1
    * oxabl_handles bumped from 0.2.9 to 0.2.10
    * oxabl_index bumped from 5.2.1 to 5.3.0
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
    * oxabl_nulls bumped from 0.2.9 to 0.2.10
    * oxabl_scope bumped from 0.2.9 to 0.2.10
    * oxabl_semantic bumped from 5.1.0 to 5.2.0
  * dev-dependencies
    * oxabl_index bumped from 5.2.1 to 5.3.0
    * oxabl_schema bumped from 0.4.7 to 0.5.0
    * oxabl_parser bumped from 4.1.0 to 4.1.1
    * oxabl_preprocessor bumped from 0.8.2 to 0.8.3
    * oxabl_workspace bumped from 3.6.1 to 3.6.2

## [5.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v5.0.5...oxabl_lint-v5.1.0) (2026-11-20)


### Features

* ABL document outline, and no-setup defaults for the editor ([375b8c4](https://github.com/oxabl-project/oxabl/commit/375b8c4704d4de20e8104c188fb0b9b7d6f2f855))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_effects bumped from 0.3.6 to 0.3.7
    * oxabl_flow bumped from 0.3.8 to 0.4.0
    * oxabl_handles bumped from 0.2.8 to 0.2.9
    * oxabl_index bumped from 5.2.0 to 5.2.1
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
    * oxabl_nulls bumped from 0.2.8 to 0.2.9
    * oxabl_scope bumped from 0.2.8 to 0.2.9
    * oxabl_semantic bumped from 5.0.5 to 5.1.0
  * dev-dependencies
    * oxabl_index bumped from 5.2.0 to 5.2.1
    * oxabl_schema bumped from 0.4.6 to 0.4.7
    * oxabl_parser bumped from 4.0.5 to 4.1.0
    * oxabl_preprocessor bumped from 0.8.1 to 0.8.2
    * oxabl_workspace bumped from 3.6.0 to 3.6.1

## [5.0.5](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v5.0.4...oxabl_lint-v5.0.5) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.5 to 0.3.6
    * oxabl_flow bumped from 0.3.7 to 0.3.8
    * oxabl_handles bumped from 0.2.7 to 0.2.8
    * oxabl_index bumped from 5.1.0 to 5.2.0
    * oxabl_nulls bumped from 0.2.7 to 0.2.8
    * oxabl_scope bumped from 0.2.7 to 0.2.8
    * oxabl_semantic bumped from 5.0.4 to 5.0.5
  * dev-dependencies
    * oxabl_index bumped from 5.1.0 to 5.2.0
    * oxabl_schema bumped from 0.4.5 to 0.4.6
    * oxabl_parser bumped from 4.0.4 to 4.0.5
    * oxabl_preprocessor bumped from 0.8.0 to 0.8.1
    * oxabl_workspace bumped from 3.5.0 to 3.6.0

## [5.0.4](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v5.0.3...oxabl_lint-v5.0.4) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.4 to 0.3.5
    * oxabl_flow bumped from 0.3.6 to 0.3.7
    * oxabl_handles bumped from 0.2.6 to 0.2.7
    * oxabl_index bumped from 5.0.3 to 5.1.0
    * oxabl_nulls bumped from 0.2.6 to 0.2.7
    * oxabl_scope bumped from 0.2.6 to 0.2.7
    * oxabl_semantic bumped from 5.0.3 to 5.0.4
  * dev-dependencies
    * oxabl_index bumped from 5.0.3 to 5.1.0
    * oxabl_parser bumped from 4.0.3 to 4.0.4
    * oxabl_preprocessor bumped from 0.7.6 to 0.8.0

## [5.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v5.0.2...oxabl_lint-v5.0.3) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.3 to 0.3.4
    * oxabl_flow bumped from 0.3.5 to 0.3.6
    * oxabl_handles bumped from 0.2.5 to 0.2.6
    * oxabl_index bumped from 5.0.2 to 5.0.3
    * oxabl_nulls bumped from 0.2.5 to 0.2.6
    * oxabl_scope bumped from 0.2.5 to 0.2.6
    * oxabl_semantic bumped from 5.0.2 to 5.0.3
  * dev-dependencies
    * oxabl_index bumped from 5.0.2 to 5.0.3
    * oxabl_schema bumped from 0.4.4 to 0.4.5
    * oxabl_parser bumped from 4.0.2 to 4.0.3
    * oxabl_preprocessor bumped from 0.7.5 to 0.7.6
    * oxabl_workspace bumped from 3.4.0 to 3.5.0

## [5.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v5.0.1...oxabl_lint-v5.0.2) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.2 to 0.3.3
    * oxabl_flow bumped from 0.3.4 to 0.3.5
    * oxabl_handles bumped from 0.2.4 to 0.2.5
    * oxabl_index bumped from 5.0.1 to 5.0.2
    * oxabl_nulls bumped from 0.2.4 to 0.2.5
    * oxabl_scope bumped from 0.2.4 to 0.2.5
    * oxabl_semantic bumped from 5.0.1 to 5.0.2
  * dev-dependencies
    * oxabl_index bumped from 5.0.1 to 5.0.2
    * oxabl_parser bumped from 4.0.1 to 4.0.2
    * oxabl_preprocessor bumped from 0.7.4 to 0.7.5

## [5.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v5.0.0...oxabl_lint-v5.0.1) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.1 to 0.3.2
    * oxabl_flow bumped from 0.3.3 to 0.3.4
    * oxabl_handles bumped from 0.2.3 to 0.2.4
    * oxabl_index bumped from 5.0.0 to 5.0.1
    * oxabl_nulls bumped from 0.2.3 to 0.2.4
    * oxabl_scope bumped from 0.2.3 to 0.2.4
    * oxabl_semantic bumped from 5.0.0 to 5.0.1
  * dev-dependencies
    * oxabl_index bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.4.3 to 0.4.4
    * oxabl_parser bumped from 4.0.0 to 4.0.1
    * oxabl_preprocessor bumped from 0.7.3 to 0.7.4
    * oxabl_workspace bumped from 3.3.0 to 3.4.0

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v4.0.0...oxabl_lint-v5.0.0) (2026-11-10)


### ⚠ BREAKING CHANGES

* **semantic:** an inherited buffer reads its table and statements resolve inherited records

### Bug Fixes

* **semantic:** an inherited buffer reads its table and statements resolve inherited records ([aeaa593](https://github.com/oxabl-project/oxabl/commit/aeaa59328fa762e0246b3df03787e961f0f74749))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.0 to 0.3.1
    * oxabl_index bumped from 4.0.0 to 5.0.0
    * oxabl_semantic bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_index bumped from 4.0.0 to 5.0.0

## [4.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v3.0.2...oxabl_lint-v4.0.0) (2026-11-06)


### ⚠ BREAKING CHANGES

* **index:** inherited data members are in scope in a subclass

### Bug Fixes

* **cli:** user-facing gaps found while writing the user docs ([d34d5e7](https://github.com/oxabl-project/oxabl/commit/d34d5e790391fddecf68ced90ba79edd8c20e432))
* **index:** inherited data members are in scope in a subclass ([fde4113](https://github.com/oxabl-project/oxabl/commit/fde41134d4d4cfd7f2d6a8e70f00bbe759146d70))
* **lint:** unknown-table-or-field describes what it reports ([c8198ef](https://github.com/oxabl-project/oxabl/commit/c8198ef126b7c50e86e50e1f8ec0452be1c1ed47))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_effects bumped from 0.2.2 to 0.3.0
    * oxabl_flow bumped from 0.3.2 to 0.3.3
    * oxabl_handles bumped from 0.2.2 to 0.2.3
    * oxabl_index bumped from 3.1.0 to 4.0.0
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_nulls bumped from 0.2.2 to 0.2.3
    * oxabl_scope bumped from 0.2.2 to 0.2.3
    * oxabl_semantic bumped from 3.0.2 to 4.0.0
  * dev-dependencies
    * oxabl_index bumped from 3.1.0 to 4.0.0
    * oxabl_schema bumped from 0.4.2 to 0.4.3
    * oxabl_parser bumped from 3.0.2 to 4.0.0
    * oxabl_preprocessor bumped from 0.7.2 to 0.7.3
    * oxabl_workspace bumped from 3.2.0 to 3.3.0

## [3.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v3.0.1...oxabl_lint-v3.0.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.2.1 to 0.2.2
    * oxabl_flow bumped from 0.3.1 to 0.3.2
    * oxabl_handles bumped from 0.2.1 to 0.2.2
    * oxabl_index bumped from 3.0.1 to 3.1.0
    * oxabl_nulls bumped from 0.2.1 to 0.2.2
    * oxabl_scope bumped from 0.2.1 to 0.2.2
    * oxabl_semantic bumped from 3.0.1 to 3.0.2
  * dev-dependencies
    * oxabl_index bumped from 3.0.1 to 3.1.0
    * oxabl_schema bumped from 0.4.1 to 0.4.2
    * oxabl_parser bumped from 3.0.1 to 3.0.2
    * oxabl_preprocessor bumped from 0.7.1 to 0.7.2
    * oxabl_workspace bumped from 3.1.0 to 3.2.0

## [3.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v3.0.0...oxabl_lint-v3.0.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.2.0 to 0.2.1
    * oxabl_flow bumped from 0.3.0 to 0.3.1
    * oxabl_handles bumped from 0.2.0 to 0.2.1
    * oxabl_index bumped from 3.0.0 to 3.0.1
    * oxabl_nulls bumped from 0.2.0 to 0.2.1
    * oxabl_scope bumped from 0.2.0 to 0.2.1
    * oxabl_semantic bumped from 3.0.0 to 3.0.1
  * dev-dependencies
    * oxabl_index bumped from 3.0.0 to 3.0.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1
    * oxabl_parser bumped from 3.0.0 to 3.0.1
    * oxabl_preprocessor bumped from 0.7.0 to 0.7.1
    * oxabl_workspace bumped from 3.0.0 to 3.1.0

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v2.0.0...oxabl_lint-v3.0.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **parser:** `StreamOperation::From` and `StreamOperation::To` now carry a `StreamTarget` instead of an `Expression`; the new `StreamTarget::FileName` holds the bare file name.
* **parser:** StatementKind::Message gains a fields field.
* **parser:** StatementKind::Update and StatementKind::Set gain a fields field.
* **parser:** StatementKind::Update and StatementKind::Set have a new `options` field.
* **analysis:** oxabl_lint::RunShared now has a lifetime parameter so it can borrow a callee summary provider. Types that store RunShared must supply that lifetime.
* **parser:** oxabl_lexer::Kind adds the Stop variant. Exhaustive matches must handle it.
* **parser:** StatementKind::Form and StatementKind::DefineFrame have a new `fields: Vec<FrameField>` field.
* **parser:** StatementKind has a new WaitFor variant; WAIT-FOR no longer parses to Skipped.
* **parser:** StatementKind has a new Apply variant; APPLY no longer parses to Skipped.
* **parser:** StatementKind has new Enable, Disable, Hide and View variants; those statements no longer parse to Skipped.
* **parser:** StatementKind has new Update and Set variants; UPDATE and SET no longer parse to Skipped.
* **parser:** StatementKind has new Form and DefineWidget variants and SymbolKind has a new Widget variant; FORM and static widget definitions no longer parse to Skipped.
* **parser:** StatementKind has new Pause, Down and Up variants; PAUSE, DOWN and UP no longer parse to Skipped.
* **parser:** StatementKind has new Export and Import variants; EXPORT and IMPORT no longer parse to Skipped.
* **scope:** `oxabl_semantic::AnalysisContext` has a new public field, `elided_includes`, so a struct literal of it no longer compiles. Build it with `AnalysisContext::new` and `with_elided_includes`.
* **lexer:** `share`, `share-`, `share-l`, `share-lo` and `share-loc` now lex as `Kind::ShareLock`, not `Kind::Identifier`.
* **parser:** StatementKind has a new Put variant; PUT no longer parses to Skipped.
* **parser:** Statement has a new public field, skipped_tail.
* **parser:** StatementKind::Procedure has a new `is_external` field. Code that builds or destructures it without `..` must add the field.
* **lexer:** `OnAction::PersistentRun` gains `in_handle`.
* **lint:** `oxabl_analyze::CollectedDiagnostics` has a new public field, `include_findings`. Code that builds it with a struct literal must set it or use `..Default::default()`.
* **handles:** `oxabl_semantic::AnalysisContext` has a new public field, `include_regions`. Code that builds it with a struct literal must set it;
* **parser:** `StatementKind::Class` has a new field, `use_widget_pool`. Code that builds the variant or matches it without `..` must name it.
* **parser:** new `StatementKind::ReleaseObject` and
* **parser:** `StatementKind::Do`, `Repeat` and `ForEach` have a new
* **semantic:** `SymbolKind` has a new `Sequence` variant.
* **parser:** StatementKind has a new VariableDeclarationList variant, so exhaustive matches on StatementKind must handle it.
* **lint:** StatementKind::Procedure gains an is_prototype field.

### Features

* **analysis:** add callee summaries and database explanations ([ac6fd5d](https://github.com/oxabl-project/oxabl/commit/ac6fd5d57965e713c8df46086e5c9d5419427682))
* **effects:** strict ABL M4: call graph, database effects, callee summaries, DB001 and explain ([f68126d](https://github.com/oxabl-project/oxabl/commit/f68126d6b8d4f7718558a542abfdc90a43b7cf7e))
* **lexer:** lex OBJECT, WIDGET and BUFFER-NAME as keywords ([cb99b14](https://github.com/oxabl-project/oxabl/commit/cb99b14ba33e78f13b12b00606b66f3726118e2d))
* **lint:** add CL003 signature-mismatch and CL004 unresolved-call ([d43dd19](https://github.com/oxabl-project/oxabl/commit/d43dd1908b435043accbfda80847578f005d26e9))
* **lint:** add NL001 and NL002 unknown-value warnings ([17e0c6c](https://github.com/oxabl-project/oxabl/commit/17e0c6c0c6f94ba01729a4b3bf50b3380722cd28))
* **lint:** add NL004 nullable-db-field ([0ea9cd2](https://github.com/oxabl-project/oxabl/commit/0ea9cd24ad501d88c919c0ec4694a793b5443127))
* **lint:** add the strict.access rule DB001 find-in-loop ([df71f57](https://github.com/oxabl-project/oxabl/commit/df71f57b41299e34f0fd02a86733120a378de266))
* **lint:** add the strict.handles rules HD001-HD005 ([0dd3530](https://github.com/oxabl-project/oxabl/commit/0dd3530cbf90c1f073a5243dc501eb6f1a60b6b1))
* **lint:** add the strict.locks rules LK001-LK003 ([318f55f](https://github.com/oxabl-project/oxabl/commit/318f55fd9a7367bf78a6475fb75056bc494abc2f))
* **lint:** add the strict.nulls rule NL003 field-after-failed-find ([66c4579](https://github.com/oxabl-project/oxabl/commit/66c457953ffdb95eabc445fc5847debce0fa9cb8))
* **lint:** add the strict.transactions rules TX001-TX005 ([1253cc8](https://github.com/oxabl-project/oxabl/commit/1253cc83c520d4f321abafe9c7704b76641905bd))
* **lint:** report LINT0006 dead stores at every write form ([248b988](https://github.com/oxabl-project/oxabl/commit/248b988aedfa848e9de487d9e34fc826ca15e8e2)), closes [#131](https://github.com/oxabl-project/oxabl/issues/131)
* **lint:** strict ABL M6 slice 1: CL003 signature-mismatch and CL004 unresolved-call ([16f4256](https://github.com/oxabl-project/oxabl/commit/16f425673616cb68c743c902b1d4abf256239e3f))
* **nulls:** NL004 nullable-db-field ([7515ae3](https://github.com/oxabl-project/oxabl/commit/7515ae326c0326fd984cc5b61e8a33e49d38e772))
* **nulls:** strict ABL M5: oxabl_nulls, NL001, NL002 and NL003 ([906d636](https://github.com/oxabl-project/oxabl/commit/906d636b6a35509bce15cb92cda5aefda72dd527))
* **nulls:** treat database fields the schema starts at ? as sources of unknown values ([3b39aba](https://github.com/oxabl-project/oxabl/commit/3b39abaecb3b1477f1a2e26444511e27ca7c6ced))
* **parser:** accept USING-imported keyword class names and OE12 VAR lists ([498faa2](https://github.com/oxabl-project/oxabl/commit/498faa2a248db29222384e7735c1aa6ccbe70f57))
* **parser:** credit reads inside the skipped tails of modelled statements ([c93aa74](https://github.com/oxabl-project/oxabl/commit/c93aa742c3f49dc3b1621cb641d003860dfe0c83)), closes [#134](https://github.com/oxabl-project/oxabl/issues/134)
* **parser:** declare frame fields of FORM and DEFINE FRAME ([de9817d](https://github.com/oxabl-project/oxabl/commit/de9817d06e20866f0eff98c311ae92c24bba6d9e))
* **parser:** declare frame fields of UPDATE and SET ([ffb8263](https://github.com/oxabl-project/oxabl/commit/ffb82636fd6767d0b1864f48e09ee400396ea734))
* **parser:** declare the AS/LIKE field of a MESSAGE SET/UPDATE phrase ([72b77a3](https://github.com/oxabl-project/oxabl/commit/72b77a306d99c7b46e3445d515a3cd5ce2d11789))
* **parser:** head-parse APPLY ([ef487a1](https://github.com/oxabl-project/oxabl/commit/ef487a1f35ab24a6f90973a304e242101c8e9957)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse ENABLE, DISABLE, HIDE and VIEW ([d983d80](https://github.com/oxabl-project/oxabl/commit/d983d80ca20ccc87d952289215f20e47bd059980)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse EXPORT and IMPORT ([59f6c2c](https://github.com/oxabl-project/oxabl/commit/59f6c2c074d9d2a0f2f2038e60d171e48532f1e3)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse FORM and declare static widgets ([27d2c24](https://github.com/oxabl-project/oxabl/commit/27d2c2487060f605c4f7b042fb12e5a27f62b7a8)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse PAUSE, DOWN and UP ([b16c0eb](https://github.com/oxabl-project/oxabl/commit/b16c0ebab1fb7a91a4db041b9f7ae6e5198c46e2)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse PUT and trim the harvest of OS-* file statements ([ba9faee](https://github.com/oxabl-project/oxabl/commit/ba9faeef75aa39f3b549c9c13b7ae2b2580f2801)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse UPDATE and SET ([c2882f4](https://github.com/oxabl-project/oxabl/commit/c2882f45a574bdb676c110a4be0fe8372856a77c)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse WAIT-FOR ([7179cea](https://github.com/oxabl-project/oxabl/commit/7179cea2f0c45f2afa8dd852a4671cc020d5cf07)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** mark EXTERNAL procedure declarations ([aee65aa](https://github.com/oxabl-project/oxabl/commit/aee65aa962334a06fb829d839a254ee6ba35c1d0))
* **parser:** model the handle-lifetime statements ([86c7938](https://github.com/oxabl-project/oxabl/commit/86c793879ff33e210d4253563aaa8af1dee90b9d))
* **parser:** record USE-WIDGET-POOL on a class ([2b7fbbf](https://github.com/oxabl-project/oxabl/commit/2b7fbbf00dc2cda3a729f7d542c71a7528969490))
* **scope:** strict-analysis M3: oxabl_scope, the LISTING harness, LK001-LK003 and TX001-TX005 ([d4779c9](https://github.com/oxabl-project/oxabl/commit/d4779c9f0ff420c55403a67b93c773dd24a4c6dd))
* **semantic:** recognize documented OpenEdge built-in types ([a528bbc](https://github.com/oxabl-project/oxabl/commit/a528bbc0f7953dcc355a88c91e2a5438099f1d37)), closes [#154](https://github.com/oxabl-project/oxabl/issues/154)
* **semantic:** resolve abbreviated schema table names ([4a6a265](https://github.com/oxabl-project/oxabl/commit/4a6a26530ca683521f958d4270f0fe8eddd9e6eb))
* **semantic:** resolve sequence operands against the loaded schema ([95bbbc2](https://github.com/oxabl-project/oxabl/commit/95bbbc25011cdb0bf5341825c8ff072fd67839fb)), closes [#185](https://github.com/oxabl-project/oxabl/issues/185)


### Bug Fixes

* **handles:** close false-positive causes found in the HD001-HD005 triage ([d4e211c](https://github.com/oxabl-project/oxabl/commit/d4e211ce75927af28a0370fbd4966e73970b78ad))
* **handles:** model calls, :HANDLE identity, unmapped frees, COPY-LOB, shadowed frees and a work budget ([05f23ef](https://github.com/oxabl-project/oxabl/commit/05f23ef729196a3175317ac9d3b89815c3042c03))
* **handles:** read only the callee bodies that run, and bound the read ([613fad3](https://github.com/oxabl-project/oxabl/commit/613fad34c004b5b5853a7d42470f6790a0026d1d))
* **handles:** read what a callee does with a handle, resolve methods by receiver ([9227fe2](https://github.com/oxabl-project/oxabl/commit/9227fe2c7ea3907a02116b1e8c4b8fe6004fa3d5))
* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **lexer:** lex SHARE as the abbreviation of SHARE-LOCK ([232929e](https://github.com/oxabl-project/oxabl/commit/232929e0e7d9a87e44f59500c317e8dcd89f9f64))
* **lint:** give LK001 a CAN-FIND message and help of its own ([be1ebfd](https://github.com/oxabl-project/oxabl/commit/be1ebfdc70fb8d77c8d68ef0d7f807c46811925c))
* **lint:** judge a scalar assigned to an EXTENT variable against the element type ([7358d88](https://github.com/oxabl-project/oxabl/commit/7358d889f6323c13fc40df9b37861c40e6e62938)), closes [#182](https://github.com/oxabl-project/oxabl/issues/182)
* **lint:** leave a recovered parse unjudged by the strict.handles rules ([4396af1](https://github.com/oxabl-project/oxabl/commit/4396af1a570ed4b05bb594d733fdd44d86705c37))
* **lint:** name TX005 in the LK002 help only when TX005 reports the raise ([024030a](https://github.com/oxabl-project/oxabl/commit/024030a0ea4f8406f105bb9c8016af8e4b513612))
* **lint:** read RUN ... ON SESSION as the local session in TX004 ([300b444](https://github.com/oxabl-project/oxabl/commit/300b4445f7886e067b9eda11d27bac06e5727b57))
* **lint:** report handle findings anchored in an include at the use site ([b414a76](https://github.com/oxabl-project/oxabl/commit/b414a76e4179e87c6b78a06d8fa732b883a631af))
* **lint:** report LINT0006 at a write inside CREATE ... TRIGGERS ([b8c3b9b](https://github.com/oxabl-project/oxabl/commit/b8c3b9b9ef84854624005f4ad0206e19f628a962))
* **lint:** say "(or 1 other)" in NL003 and use a field the test schema has ([303da06](https://github.com/oxabl-project/oxabl/commit/303da06f5a318379bf0d5b48b37da5cc54bae4a1))
* **lint:** say that NO-LOCK in a CAN-FIND may see an uncommitted change ([d0f846c](https://github.com/oxabl-project/oxabl/commit/d0f846c7840754a60ef67bc6e4aa48ac95df5d19))
* **lint:** skip CATCH variables and EXTERNAL/IN procedure parameters in unused-variable ([0ac00a2](https://github.com/oxabl-project/oxabl/commit/0ac00a2b5f2ec41d27011a300430569310a68a5f)), closes [#195](https://github.com/oxabl-project/oxabl/issues/195) [#196](https://github.com/oxabl-project/oxabl/issues/196)
* **lint:** skip LINT0004 on an assignment that an empty reference joins ([8ef08c6](https://github.com/oxabl-project/oxabl/commit/8ef08c6a2b52e8a246f5b161fca2cc128c5d101b))
* **nulls:** forget locals that triggers or a REPEAT loop may write ([7d8a4c3](https://github.com/oxabl-project/oxabl/commit/7d8a4c34f7393b4061f8036a280d3a6f50db7bfa))
* **parser:** accept OVERRIDE in DEFINE PROPERTY ([91ca632](https://github.com/oxabl-project/oxabl/commit/91ca6324fcdb2d6ade0f63666fdaed82bbaf67cd))
* **parser:** handle STOP, comments between statement keywords, and bare metaschema fields ([a2b093b](https://github.com/oxabl-project/oxabl/commit/a2b093b74998b49260470fac9a4a25d23d3aef39))
* **parser:** keep the database qualifier of a buffer or LIKE table ([2302914](https://github.com/oxabl-project/oxabl/commit/23029149faaa223c062e3ed411fb4bf084ff5d29))
* **parser:** keep the expression of a block header ON phrase action ([c930ea0](https://github.com/oxabl-project/oxabl/commit/c930ea016dcb12e644b3df2a34ed3baf7154f6f0)), closes [#226](https://github.com/oxabl-project/oxabl/issues/226)
* **parser:** keep the expressions of UPDATE, SET, FORM and ENABLE format options ([d3436fb](https://github.com/oxabl-project/oxabl/commit/d3436fb0428577d7c363068017323fd60582791c))
* **parser:** model DEFINE WORKFILE/WORK-TABLE and the ACCUM aggregate phrase ([ad51cbc](https://github.com/oxabl-project/oxabl/commit/ad51cbc97efa8f68a6b6e0103f37e3a8977ffe7b)), closes [#159](https://github.com/oxabl-project/oxabl/issues/159) [#184](https://github.com/oxabl-project/oxabl/issues/184)
* **parser:** parse the CHOOSE statement as a skipped statement ([91bdc0b](https://github.com/oxabl-project/oxabl/commit/91bdc0b0d7f840597b5a1e56ba3c3488f4622524))
* **parser:** parse the SEEK statement and register USER as the USERID abbreviation ([73fb2f9](https://github.com/oxabl-project/oxabl/commit/73fb2f99979f98bcf25d7362b82f72683fd400e7))
* **parser:** read an unquoted OUTPUT/INPUT file name as a name ([130d384](https://github.com/oxabl-project/oxabl/commit/130d384c83d7e61c4840cecb2f155b5d0c70b680))
* **parser:** read database-qualified names in record statements ([6d8cbf1](https://github.com/oxabl-project/oxabl/commit/6d8cbf10c5e64de5963dde999b0727d24b41e697))
* **parser:** unquoted stream file names and MESSAGE UPDATE fields ([06c823c](https://github.com/oxabl-project/oxabl/commit/06c823cc47c388bbbcf63639cb32a3e8889e9a45))
* **scope:** count the screen form of ASSIGN and read written in execution order ([bf95fb7](https://github.com/oxabl-project/oxabl/commit/bf95fb795baf4e35355ee3b336d489ca6b5ca2bb))
* **scope:** let an include that did not arrive between statements hide a write or a release ([5afe7fd](https://github.com/oxabl-project/oxabl/commit/5afe7fd02ac03eb367e9b5cf08318325605f2575))
* **scope:** read a lock that unexpanded text may hide as Unknown ([ca9caae](https://github.com/oxabl-project/oxabl/commit/ca9caae9d8ed232f1a64271222b2fac34c58813e))
* **semantic:** an unqualified name under an unread superclass is unknowable ([07b4825](https://github.com/oxabl-project/oxabl/commit/07b4825df5c4b3e037d2912aade44fc8df5ed582)), closes [#178](https://github.com/oxabl-project/oxabl/issues/178)
* **semantic:** bind FOR EACH to the buffer already in scope ([cf17969](https://github.com/oxabl-project/oxabl/commit/cf17969bf7c59e7a3cf995e62a4e88ba72c18640)), closes [#179](https://github.com/oxabl-project/oxabl/issues/179)
* **semantic:** credit an assignment through a pseudo-function to its operand ([c778506](https://github.com/oxabl-project/oxabl/commit/c7785061c695c5fece3dbeaa9cc916b06f0ce3e6)), closes [#156](https://github.com/oxabl-project/oxabl/issues/156)
* **semantic:** credit reads in arguments of a method call inside a member-access chain ([73ecd48](https://github.com/oxabl-project/oxabl/commit/73ecd48e9262f1832f9af2b23b126ce817f02903)), closes [#197](https://github.com/oxabl-project/oxabl/issues/197) [#157](https://github.com/oxabl-project/oxabl/issues/157)
* **semantic:** declare the NEW and OLD buffers of a TRIGGER PROCEDURE ([11c7d3a](https://github.com/oxabl-project/oxabl/commit/11c7d3aabbdb72f2a5769e8f6c37088c81e57507))
* **semantic:** declare TRIGGER PROCEDURE buffers only for a table that resolves ([0fb98cf](https://github.com/oxabl-project/oxabl/commit/0fb98cfa7b68ec041e16f2b174515bb276ffae3e))
* **semantic:** do not report a `..` RUN target as absent ([5c3074f](https://github.com/oxabl-project/oxabl/commit/5c3074f68c83213c99bc9c01e17d69e96d32687e)), closes [#227](https://github.com/oxabl-project/oxabl/issues/227)
* **semantic:** read ON ... OF targets and register missing built-ins ([a5899ba](https://github.com/oxabl-project/oxabl/commit/a5899ba049ea4d16c57feaf21f8f709996c8b050))
* **semantic:** resolve stream operands and value-before-parenthesis items ([38bc1f1](https://github.com/oxabl-project/oxabl/commit/38bc1f18006d8ae27ff01e720f60dad033277a70))
* **semantic:** resolve the type operand of CAST, TYPE-OF and GET-CLASS as a type ([0e837c6](https://github.com/oxabl-project/oxabl/commit/0e837c6b614ad9a4efbdeaeac40551d9bc7bfb7f)), closes [#155](https://github.com/oxabl-project/oxabl/issues/155)
* **semantic:** resolve unqualified fields against temp-tables in scope ([337f1ac](https://github.com/oxabl-project/oxabl/commit/337f1acc079d6dadda328a28eac683a3094e714b)), closes [#160](https://github.com/oxabl-project/oxabl/issues/160)
* sweep of 25 open parser, semantic, lint and schema issues ([f01fcce](https://github.com/oxabl-project/oxabl/commit/f01fcce408f13c4c20050f712a683435b57a4a46))
* UPDATE/SET frame fields, shared summaries in check --watch, rustdoc links ([bd0df69](https://github.com/oxabl-project/oxabl/commit/bd0df6971eb692a65dcbc18ac89c160319952a01))


### Performance Improvements

* **flow:** read block headers from the parser's tokens ([a1a0f78](https://github.com/oxabl-project/oxabl/commit/a1a0f78a8215fd984637c916ea2b939c2f87822d))
* **lint:** assert bench fixtures parse and trigger their target rules ([2edbb48](https://github.com/oxabl-project/oxabl/commit/2edbb48766ff118b6ae779cabfca170acc33807b)), closes [#132](https://github.com/oxabl-project/oxabl/issues/132)
* **lint:** benchmark lint_file and the registry on realistic fixtures ([ae504b1](https://github.com/oxabl-project/oxabl/commit/ae504b1ef57a955992cd513ea2f70638d85f6b37)), closes [#132](https://github.com/oxabl-project/oxabl/issues/132)
* **lint:** build the CFGs once for the scope and handle analyses ([b72e92a](https://github.com/oxabl-project/oxabl/commit/b72e92a3a3bab5b0f7fea6a9a1fcf2eeba79a1c7))
* **lint:** decide on sharing the CFGs at the first handles rule ([eb834d5](https://github.com/oxabl-project/oxabl/commit/eb834d5cae673e2dfc5ae0b162df818bae810098))
* **lint:** find the skipped statements once per file in LK002 ([ada4a20](https://github.com/oxabl-project/oxabl/commit/ada4a205d218e08572e610f3f2adef5202a903a3))
* **lint:** give the realistic bench the parsed tokens, as check does ([ff1b2ff](https://github.com/oxabl-project/oxabl/commit/ff1b2ff3641194928406d7ea7526db2032ae2eb0))
* **lint:** lex a TX003 or TX004 statement only inside a transaction ([bde529f](https://github.com/oxabl-project/oxabl/commit/bde529f86d8f95518e72e7636355fd1489340b29))
* **lint:** pass the parsed tokens to the scope analysis ([901b4a0](https://github.com/oxabl-project/oxabl/commit/901b4a04bcecd4563db55ce99fcaee9ad2d57c02))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_effects bumped from 0.1.0 to 0.2.0
    * oxabl_flow bumped from 0.2.0 to 0.3.0
    * oxabl_handles bumped from 0.1.0 to 0.2.0
    * oxabl_index bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
    * oxabl_nulls bumped from 0.1.0 to 0.2.0
    * oxabl_scope bumped from 0.1.0 to 0.2.0
    * oxabl_semantic bumped from 2.0.0 to 3.0.0
  * dev-dependencies
    * oxabl_index bumped from 2.0.0 to 3.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
    * oxabl_parser bumped from 2.0.0 to 3.0.0
    * oxabl_preprocessor bumped from 0.6.0 to 0.7.0
    * oxabl_workspace bumped from 2.0.0 to 3.0.0

## [2.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v1.1.1...oxabl_lint-v2.0.0) (2026-10-14)


### ⚠ BREAKING CHANGES

* **parser:** DataType has a new variant, Generic, and ExpressionKind::New has a new field, type_arguments. Code that matches DataType exhaustively, or builds or matches New without `..`, must handle them.
* **parser:** StatementKind::Function has a new field, prototype_parameters. Code that builds the variant or matches it without `..` must name it.
* **lint:** a diagnostic is now reported at its rule's default severity when nothing configures the rule. With an empty LintSeverityMap, unknown-table-or-field and type-mismatch-assignment now report as warnings, as [workspace.lint] already documented.
* **parser:** `StatementKind` gains an `Annotation` variant, so exhaustive matches over it need a new arm.
* **semantic:** oxabl_semantic::ClassDescriptor (re-exported by oxabl) has a new public field, imports, so struct literals need it. A new public type, ImportContext, is exported from both crates.

### Features

* **cli:** check context-free strict rules in the include files of a walked tree ([7b931f0](https://github.com/oxabl-project/oxabl/commit/7b931f0770f0149ff22c6f0c35658085682797c5))
* **lint:** add a public rule registry with rule groups ([352f942](https://github.com/oxabl-project/oxabl/commit/352f942df9a5db018e04f3a158a95c6c1fc6f99b))
* **lint:** add the syntactic strict rules CL001, CL002, CL005 and TX006 ([1467921](https://github.com/oxabl-project/oxabl/commit/1467921f019e6e4dd5fef38ca163d662aaaeb6b2))
* **lint:** register CL001, CL002, CL005 and TX006 in their strict groups ([714834e](https://github.com/oxabl-project/oxabl/commit/714834e13ebb313b70c94ca7dc1438215304e3c4))
* **parser:** keep the parameters of a function prototype ([038c3ff](https://github.com/oxabl-project/oxabl/commit/038c3ff21b19654b47dcb17f5e153d3a42a58e80))
* **parser:** keep the type arguments of a generic class name ([6f5e3cb](https://github.com/oxabl-project/oxabl/commit/6f5e3cb11f3e20f4fa2c89e191c6e18c247b4ab9))
* **parser:** parse ABL annotations as a statement ([0de3bb6](https://github.com/oxabl-project/oxabl/commit/0de3bb6408e74e1bdbc729288713880d2d23bc90))


### Bug Fixes

* **lint:** ask for NO-UNDO on both sides of a shared definition ([9281841](https://github.com/oxabl-project/oxabl/commit/9281841487ca3f0edb0f67b81c1dc345a6f70228))
* **lint:** lower only the findings an includer can change ([4e29dbc](https://github.com/oxabl-project/oxabl/commit/4e29dbc0cf283ae44d61891eb1b44173b0ca53de))
* **lint:** lower the confidence of includer-dependent fragment findings ([4fcec91](https://github.com/oxabl-project/oxabl/commit/4fcec91f4528a01993297ec2456a7555bd969046))
* **lint:** make block-var-used-outside path-aware ([4bc6785](https://github.com/oxabl-project/oxabl/commit/4bc67857b18afb558a3e19d5fe9b09c0f774076a)), closes [#124](https://github.com/oxabl-project/oxabl/issues/124) [#126](https://github.com/oxabl-project/oxabl/issues/126)
* **lint:** read include fragments without comments, undefines and local defines ([aaf66ed](https://github.com/oxabl-project/oxabl/commit/aaf66ede95ce599dbdc4d66ca20abb3f57d6056a))
* **lint:** reset block-var-used-outside at UNDO statements ([6ec7165](https://github.com/oxabl-project/oxabl/commit/6ec7165d81ce073bc6b340bc0f578b3c2e174fad))
* **semantic:** read a parent's supertypes through the declaring file's imports ([fcfc554](https://github.com/oxabl-project/oxabl/commit/fcfc55497b368819c74d5d2d8454010f083d9892))


### Performance Improvements

* **lint:** add a benchmark for block-hoisted variables ([d9ff7b6](https://github.com/oxabl-project/oxabl/commit/d9ff7b696d785cc94b5411033d2b440b7012196d))
* **lint:** build one unit and solve once per block for LINT0005 ([4d61b17](https://github.com/oxabl-project/oxabl/commit/4d61b17c80287480aea40a417bc7e4bd93c60c84))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 1.0.0 to 2.0.0
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_flow bumped from 0.1.0 to 0.2.0
    * oxabl_lexer bumped from 1.0.1 to 1.0.2
    * oxabl_semantic bumped from 1.1.1 to 2.0.0
  * dev-dependencies
    * oxabl_index bumped from 1.0.3 to 2.0.0
    * oxabl_schema bumped from 0.3.0 to 0.3.1
    * oxabl_parser bumped from 1.0.4 to 2.0.0
    * oxabl_preprocessor bumped from 0.5.2 to 0.6.0
    * oxabl_workspace bumped from 1.0.3 to 2.0.0

## [1.1.1](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v1.1.0...oxabl_lint-v1.1.1) (2026-10-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_semantic bumped from 1.1.0 to 1.1.1
  * dev-dependencies
    * oxabl_index bumped from 1.0.2 to 1.0.3
    * oxabl_parser bumped from 1.0.3 to 1.0.4

## [1.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v1.0.3...oxabl_lint-v1.1.0) (2026-09-21)


### Features

* **schema:** ship the OpenEdge metaschema so `_file` and friends resolve ([#189](https://github.com/oxabl-project/oxabl/issues/189)) ([0367b60](https://github.com/oxabl-project/oxabl/commit/0367b608273df8e20bb6c89495e27f23d8e50da2)), closes [#151](https://github.com/oxabl-project/oxabl/issues/151)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_semantic bumped from 1.0.3 to 1.1.0
  * dev-dependencies
    * oxabl_index bumped from 1.0.1 to 1.0.2
    * oxabl_schema bumped from 0.2.3 to 0.3.0

## [1.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v1.0.2...oxabl_lint-v1.0.3) (2026-09-21)


### Bug Fixes

* analyze include roots as fragments ([#166](https://github.com/oxabl-project/oxabl/issues/166)) ([dba8a3c](https://github.com/oxabl-project/oxabl/commit/dba8a3cb0cdea9f753ae6e1161bd36aeb3014409))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_semantic bumped from 1.0.2 to 1.0.3
  * dev-dependencies
    * oxabl_index bumped from 1.0.0 to 1.0.1
    * oxabl_schema bumped from 0.2.2 to 0.2.3
    * oxabl_parser bumped from 1.0.2 to 1.0.3
    * oxabl_preprocessor bumped from 0.5.1 to 0.5.2
    * oxabl_workspace bumped from 1.0.2 to 1.0.3

## [1.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v1.0.1...oxabl_lint-v1.0.2) (2026-08-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_semantic bumped from 1.0.1 to 1.0.2
  * dev-dependencies
    * oxabl_index bumped from 0.1.2 to 1.0.0
    * oxabl_schema bumped from 0.2.1 to 0.2.2
    * oxabl_parser bumped from 1.0.1 to 1.0.2
    * oxabl_preprocessor bumped from 0.5.0 to 0.5.1
    * oxabl_workspace bumped from 1.0.1 to 1.0.2

## [1.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v1.0.0...oxabl_lint-v1.0.1) (2026-08-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.0.0 to 1.1.0
    * oxabl_semantic bumped from 1.0.0 to 1.0.1
  * dev-dependencies
    * oxabl_index bumped from 0.1.1 to 0.1.2
    * oxabl_schema bumped from 0.2.0 to 0.2.1
    * oxabl_lexer bumped from 1.0.0 to 1.0.1
    * oxabl_parser bumped from 1.0.0 to 1.0.1
    * oxabl_preprocessor bumped from 0.4.0 to 0.5.0
    * oxabl_workspace bumped from 1.0.0 to 1.0.1

## [1.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v0.1.0...oxabl_lint-v1.0.0) (2026-08-04)


### ⚠ BREAKING CHANGES

* `SymbolTable::inherited_member_type` and `record_inherited_member_type` are removed; read `Symbol::data_type`.
* **semantic:** UnresolvedReason gains NotFoundInWorkspace and Unknowable. An exhaustive match on it will no longer compile. Both are skip-listed by every lint rule, so no diagnostic changes.

### Features

* **ast:** full-fidelity spans on AST wrapper nodes ([#91](https://github.com/oxabl-project/oxabl/issues/91)) ([2e774b1](https://github.com/oxabl-project/oxabl/commit/2e774b1338bd9c9ff0db014e2cdc238db10801a7))
* capture SHARED/NEW SHARED flags on variable, temp-table, and buffer defines ([04abd6c](https://github.com/oxabl-project/oxabl/commit/04abd6c4860d6b3c0049a08c258b65c044b6e3b5))
* capture SHARED/NEW SHARED flags on variable, temp-table, and buffer defines ([2be6087](https://github.com/oxabl-project/oxabl/commit/2be60876efbe135278129e0f282e99794f3de1b9))
* close residual LINT0001 language-coverage gaps ([#58](https://github.com/oxabl-project/oxabl/issues/58)) ([b3124fd](https://github.com/oxabl-project/oxabl/commit/b3124fdf3fe6c60472e94e5d6fa4f63b3e84d1a1))
* judge the cross-file population, and drain the top of the unmodelled-statement suppression ([#153](https://github.com/oxabl-project/oxabl/issues/153)) ([a1e03e6](https://github.com/oxabl-project/oxabl/commit/a1e03e6e1484ebd1bf3a7e6b194c74df8affbc4b))
* **lint:** add block-var-used-outside advisory (LINT0005) ([#123](https://github.com/oxabl-project/oxabl/issues/123)) ([e870d5b](https://github.com/oxabl-project/oxabl/commit/e870d5bb228cf442af933d9c257ab8b569bba726))
* **lint:** credit table parameters, split dead stores into LINT0006 ([#129](https://github.com/oxabl-project/oxabl/issues/129)) ([d539c31](https://github.com/oxabl-project/oxabl/commit/d539c31d7b90cfac43b54a9370adbe5097130268))
* **lsp:** ship `oxabl lsp` diagnostics-to-editor skeleton ([#90](https://github.com/oxabl-project/oxabl/issues/90)) ([d025e3d](https://github.com/oxabl-project/oxabl/commit/d025e3da8f97337e66d4ead1685ae38f88573adf))
* **oxabl_lint:** add lint crate with 4 v1 rules (Phase 5) ([ed159e6](https://github.com/oxabl-project/oxabl/commit/ed159e61419770b4b8341d9d227d4f7cbe607556))
* resolve abbreviated built-in function calls in undefined-symbol lint ([3f45edd](https://github.com/oxabl-project/oxabl/commit/3f45edd11e2f33f6c924a14d1d43c772ae8bcd47))
* resolve abbreviated built-in function calls in undefined-symbol lint ([7f763a3](https://github.com/oxabl-project/oxabl/commit/7f763a39c99d66e8f1e45d5e598ab9d18f197f66))
* schema-backed symbol resolution for single-file field validation ([91d6097](https://github.com/oxabl-project/oxabl/commit/91d6097ed888c10d9f4c268d93bc5225bd72c055))
* seed full ABL system-handle set for LINT0001 ([b461dd7](https://github.com/oxabl-project/oxabl/commit/b461dd7336ff86cdedc874131ef7587933e1d121))
* **semantic:** resolve cross-file names, with the rules still held still ([#147](https://github.com/oxabl-project/oxabl/issues/147)) ([8873de9](https://github.com/oxabl-project/oxabl/commit/8873de9a13f5ef5c30d584f13e63e21cea6300e0))
* **semantic:** the cross-file resolution seam, with the rules held still ([#146](https://github.com/oxabl-project/oxabl/issues/146)) ([3cee2c0](https://github.com/oxabl-project/oxabl/commit/3cee2c0a032c3e9d8176ca2740ed9c065e84824e))


### Bug Fixes

* bind FUNCTION signature params into function scope ([#68](https://github.com/oxabl-project/oxabl/issues/68)) ([#70](https://github.com/oxabl-project/oxabl/issues/70)) ([8699d86](https://github.com/oxabl-project/oxabl/commit/8699d86109b9e0035693a1db51c8423e3bf74ea9))
* complete shared-flag fields on schema-PR test fixtures after [#63](https://github.com/oxabl-project/oxabl/issues/63) merge ([d78cd4c](https://github.com/oxabl-project/oxabl/commit/d78cd4c777ac887c03b637ae7f5d7dc011a8badf))
* credit table reads in buffer, empty-table, and query forms ([#130](https://github.com/oxabl-project/oxabl/issues/130)) ([#138](https://github.com/oxabl-project/oxabl/issues/138)) ([6e39138](https://github.com/oxabl-project/oxabl/commit/6e3913885f513af727b1aee14973ff7936518132))
* eliminate unused-variable false positives from block-body parse errors ([#79](https://github.com/oxabl-project/oxabl/issues/79)) ([#80](https://github.com/oxabl-project/oxabl/issues/80)) ([e653c36](https://github.com/oxabl-project/oxabl/commit/e653c365373827ab7ec782776e987331732d8694))
* **lint:** count OUTPUT-argument passing as a use in unused-variable (LINT0002) ([#127](https://github.com/oxabl-project/oxabl/issues/127)) ([a6eabb7](https://github.com/oxabl-project/oxabl/commit/a6eabb7346ba10f31a5d1a83993eebddd3287dae))
* resolve built-in ABL functions in undefined-symbol lint ([c47b55a](https://github.com/oxabl-project/oxabl/commit/c47b55a694ec62297359d96b3bd36881965abc43)), closes [#58](https://github.com/oxabl-project/oxabl/issues/58)
* **semantic:** treat DO loop counter as a use of an existing variable ([#83](https://github.com/oxabl-project/oxabl/issues/83)) ([#85](https://github.com/oxabl-project/oxabl/issues/85)) ([9d77fcf](https://github.com/oxabl-project/oxabl/commit/9d77fcf5ae542e8aa39438f186abe046de5c65ea))
* silence LINT0001 for MAX/MIN/ABS/VALUE, NO-APPLY, lock method args ([1e997d2](https://github.com/oxabl-project/oxabl/commit/1e997d201e9d42a0240ca9958523c9c98085e4f4))
* stop three lint rules reporting variables that unmodelled statements touch ([#137](https://github.com/oxabl-project/oxabl/issues/137)) ([28c0a1e](https://github.com/oxabl-project/oxabl/commit/28c0a1e92950596d815acbb654c871036c4ed6b1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 0.5.0 to 1.0.0
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_semantic bumped from 0.1.0 to 1.0.0
  * dev-dependencies
    * oxabl_index bumped from 0.1.0 to 0.1.1
    * oxabl_schema bumped from 0.1.0 to 0.2.0
    * oxabl_lexer bumped from 0.4.1 to 1.0.0
    * oxabl_parser bumped from 0.6.0 to 1.0.0
    * oxabl_preprocessor bumped from 0.3.1 to 0.4.0
    * oxabl_workspace bumped from 0.4.0 to 1.0.0
