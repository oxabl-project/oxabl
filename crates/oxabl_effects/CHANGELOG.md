# Changelog

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.6.0...oxabl_effects-v0.7.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* **lint:** code that builds `StatementKind::Class` or `StatementKind::Interface`, or matches them without `..`, must name the new fields.
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.

### Features

* **builtin:** built-in classes from a reflected catalog ([#872](https://github.com/oxabl-project/oxabl/issues/872)) ([3e4f393](https://github.com/oxabl-project/oxabl/commit/3e4f393a86942b21abb32f7214dac9b99161c9e8))
* **lint:** find more true lock, handle and loop defects in the strict rules ([#961](https://github.com/oxabl-project/oxabl/issues/961)) ([42dd205](https://github.com/oxabl-project/oxabl/commit/42dd205726304c8d9e75b1b85fa68cec3ea0831b))
* **lint:** report ABL that compiles and then gives a wrong result, hangs or fails ([#994](https://github.com/oxabl-project/oxabl/issues/994)) ([451399b](https://github.com/oxabl-project/oxabl/commit/451399ba954efa9eb256d987e24c8b5668473b21))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))


### Bug Fixes

* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))
* take back the slowdown of the new rules, and compare benchmarks before a merge ([#978](https://github.com/oxabl-project/oxabl/issues/978)) ([d0a88c9](https://github.com/oxabl-project/oxabl/commit/d0a88c9879666405e983a37869e30c407bf1503e))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_flow bumped from 0.7.4 to 0.8.0
    * oxabl_index bumped from 11.0.0 to 12.0.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_scope bumped from 0.6.0 to 0.7.0
  * dev-dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.5.3...oxabl_effects-v0.6.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.
* **schema:** workspaces that list delta .df files see the folded schema, and SchemaLoader::load_file_alone is replaced by load_file_after.

### Features

* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))
* **schema:** lossless .df tree, schema values and the first schema-aware code rules ([#906](https://github.com/oxabl-project/oxabl/issues/906)) ([0666138](https://github.com/oxabl-project/oxabl/commit/06661380f3dd6434ab72ea0e9ac46f923ac5fdfb))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.3 to 0.7.4
    * oxabl_index bumped from 10.0.2 to 11.0.0
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0
    * oxabl_scope bumped from 0.5.3 to 0.6.0
  * dev-dependencies
    * oxabl_parser bumped from 8.0.3 to 9.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0

## [0.5.3](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.5.2...oxabl_effects-v0.5.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.2 to 0.7.3
    * oxabl_index bumped from 10.0.1 to 10.0.2
    * oxabl_schema bumped from 0.8.2 to 0.8.3
    * oxabl_scope bumped from 0.5.2 to 0.5.3
  * dev-dependencies
    * oxabl_parser bumped from 8.0.2 to 8.0.3
    * oxabl_schema bumped from 0.8.2 to 0.8.3

## [0.5.2](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.5.1...oxabl_effects-v0.5.2) (2026-12-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_flow bumped from 0.7.1 to 0.7.2
    * oxabl_index bumped from 10.0.0 to 10.0.1
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_schema bumped from 0.8.1 to 0.8.2
    * oxabl_scope bumped from 0.5.1 to 0.5.2
  * dev-dependencies
    * oxabl_parser bumped from 8.0.1 to 8.0.2
    * oxabl_schema bumped from 0.8.1 to 0.8.2

## [0.5.1](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.5.0...oxabl_effects-v0.5.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.0 to 0.7.1
    * oxabl_index bumped from 9.0.0 to 10.0.0
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.8.0 to 0.8.1
    * oxabl_scope bumped from 0.5.0 to 0.5.1
  * dev-dependencies
    * oxabl_parser bumped from 8.0.0 to 8.0.1
    * oxabl_schema bumped from 0.8.0 to 0.8.1

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.4.0...oxabl_effects-v0.5.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **build:** compile views (listing, debug list, XREF, preprocess) and check syntax ([#691](https://github.com/oxabl-project/oxabl/issues/691)) ([da52980](https://github.com/oxabl-project/oxabl/commit/da5298038b0788db7254a09787351b624426d065))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_scope bumped from 0.4.0 to 0.5.0
  * dev-dependencies
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.11...oxabl_effects-v0.4.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_flow bumped from 0.5.2 to 0.6.0
    * oxabl_index bumped from 7.0.0 to 8.0.0
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0
    * oxabl_scope bumped from 0.3.2 to 0.4.0
  * dev-dependencies
    * oxabl_parser bumped from 6.0.0 to 7.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0

## [0.3.11](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.10...oxabl_effects-v0.3.11) (2026-11-27)


### Bug Fixes

* **effects:** a read of an unknown table makes the summary partial ([#530](https://github.com/oxabl-project/oxabl/issues/530)) ([8a2d523](https://github.com/oxabl-project/oxabl/commit/8a2d52344165c87ef2b8cd428c79ee3bab9b1215))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_flow bumped from 0.5.1 to 0.5.2
    * oxabl_index bumped from 6.0.1 to 7.0.0
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2
    * oxabl_scope bumped from 0.3.1 to 0.3.2
  * dev-dependencies
    * oxabl_parser bumped from 5.0.1 to 6.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2

## [0.3.10](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.9...oxabl_effects-v0.3.10) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.5.0 to 0.5.1
    * oxabl_index bumped from 6.0.0 to 6.0.1
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
    * oxabl_schema bumped from 0.6.0 to 0.6.1
    * oxabl_scope bumped from 0.3.0 to 0.3.1
  * dev-dependencies
    * oxabl_parser bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.6.0 to 0.6.1

## [0.3.9](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.8...oxabl_effects-v0.3.9) (2026-11-24)


### Bug Fixes

* **effects:** LIKE temp-tables keep their inherited indexes ([04d70de](https://github.com/oxabl-project/oxabl/commit/04d70de485ec5367caeb3442eae858e21c56783a))
* **lint:** read date constants as DATE, accept converted INITIAL constants, and place LINT0004 findings ([1baf226](https://github.com/oxabl-project/oxabl/commit/1baf226acce5ae3a89372a1b45835e3f28b9776b))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_flow bumped from 0.4.1 to 0.5.0
    * oxabl_index bumped from 5.3.0 to 6.0.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
    * oxabl_schema bumped from 0.5.0 to 0.6.0
    * oxabl_scope bumped from 0.2.10 to 0.3.0
  * dev-dependencies
    * oxabl_parser bumped from 4.1.1 to 5.0.0
    * oxabl_schema bumped from 0.5.0 to 0.6.0

## [0.3.8](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.7...oxabl_effects-v0.3.8) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.4.0 to 0.4.1
    * oxabl_index bumped from 5.2.1 to 5.3.0
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
    * oxabl_schema bumped from 0.4.7 to 0.5.0
    * oxabl_scope bumped from 0.2.9 to 0.2.10
  * dev-dependencies
    * oxabl_parser bumped from 4.1.0 to 4.1.1
    * oxabl_schema bumped from 0.4.7 to 0.5.0

## [0.3.7](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.6...oxabl_effects-v0.3.7) (2026-11-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_flow bumped from 0.3.8 to 0.4.0
    * oxabl_index bumped from 5.2.0 to 5.2.1
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
    * oxabl_schema bumped from 0.4.6 to 0.4.7
    * oxabl_scope bumped from 0.2.8 to 0.2.9
  * dev-dependencies
    * oxabl_parser bumped from 4.0.5 to 4.1.0
    * oxabl_schema bumped from 0.4.6 to 0.4.7

## [0.3.6](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.5...oxabl_effects-v0.3.6) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.7 to 0.3.8
    * oxabl_index bumped from 5.1.0 to 5.2.0
    * oxabl_schema bumped from 0.4.5 to 0.4.6
    * oxabl_scope bumped from 0.2.7 to 0.2.8
  * dev-dependencies
    * oxabl_parser bumped from 4.0.4 to 4.0.5
    * oxabl_schema bumped from 0.4.5 to 0.4.6

## [0.3.5](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.4...oxabl_effects-v0.3.5) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.6 to 0.3.7
    * oxabl_index bumped from 5.0.3 to 5.1.0
    * oxabl_scope bumped from 0.2.6 to 0.2.7
  * dev-dependencies
    * oxabl_parser bumped from 4.0.3 to 4.0.4

## [0.3.4](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.3...oxabl_effects-v0.3.4) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.5 to 0.3.6
    * oxabl_index bumped from 5.0.2 to 5.0.3
    * oxabl_schema bumped from 0.4.4 to 0.4.5
    * oxabl_scope bumped from 0.2.5 to 0.2.6
  * dev-dependencies
    * oxabl_parser bumped from 4.0.2 to 4.0.3
    * oxabl_schema bumped from 0.4.4 to 0.4.5

## [0.3.3](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.2...oxabl_effects-v0.3.3) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.4 to 0.3.5
    * oxabl_index bumped from 5.0.1 to 5.0.2
    * oxabl_scope bumped from 0.2.4 to 0.2.5
  * dev-dependencies
    * oxabl_parser bumped from 4.0.1 to 4.0.2

## [0.3.2](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.1...oxabl_effects-v0.3.2) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.3 to 0.3.4
    * oxabl_index bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.4.3 to 0.4.4
    * oxabl_scope bumped from 0.2.3 to 0.2.4
  * dev-dependencies
    * oxabl_parser bumped from 4.0.0 to 4.0.1
    * oxabl_schema bumped from 0.4.3 to 0.4.4

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.3.0...oxabl_effects-v0.3.1) (2026-11-10)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_index bumped from 4.0.0 to 5.0.0

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.2.2...oxabl_effects-v0.3.0) (2026-11-06)


### Features

* **build:** verify compile results and cache them in a local cache ([f87a7b0](https://github.com/oxabl-project/oxabl/commit/f87a7b04a2784c79dc74f621e993b3ec49b10f06))
* **build:** verify compile results and cache them in a local cache ([61ba98e](https://github.com/oxabl-project/oxabl/commit/61ba98e6b856bdc08bb5814bf09c090a9ca15010))


### Bug Fixes

* **build:** a &gt; inside an XREF-XML attribute value does not end the element ([3874bf3](https://github.com/oxabl-project/oxabl/commit/3874bf3db908cfc82ee636f45e189dfd03fae130))
* **build:** a &gt; inside an XREF-XML attribute value does not end the element ([ae5fbe6](https://github.com/oxabl-project/oxabl/commit/ae5fbe65ca2a05e99e4fc441d11a8a8dbd6385e5))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_flow bumped from 0.3.2 to 0.3.3
    * oxabl_index bumped from 3.1.0 to 4.0.0
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_schema bumped from 0.4.2 to 0.4.3
    * oxabl_scope bumped from 0.2.2 to 0.2.3
  * dev-dependencies
    * oxabl_parser bumped from 3.0.2 to 4.0.0
    * oxabl_schema bumped from 0.4.2 to 0.4.3

## [0.2.2](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.2.1...oxabl_effects-v0.2.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.1 to 0.3.2
    * oxabl_index bumped from 3.0.1 to 3.1.0
    * oxabl_schema bumped from 0.4.1 to 0.4.2
    * oxabl_scope bumped from 0.2.1 to 0.2.2
  * dev-dependencies
    * oxabl_parser bumped from 3.0.1 to 3.0.2
    * oxabl_schema bumped from 0.4.1 to 0.4.2

## [0.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.2.0...oxabl_effects-v0.2.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.0 to 0.3.1
    * oxabl_index bumped from 3.0.0 to 3.0.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1
    * oxabl_scope bumped from 0.2.0 to 0.2.1
  * dev-dependencies
    * oxabl_parser bumped from 3.0.0 to 3.0.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.1.0...oxabl_effects-v0.2.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **analysis:** oxabl_lint::RunShared now has a lifetime parameter so it can borrow a callee summary provider. Types that store RunShared must supply that lifetime.

### Features

* **analysis:** add callee summaries and database explanations ([ac6fd5d](https://github.com/oxabl-project/oxabl/commit/ac6fd5d57965e713c8df46086e5c9d5419427682))
* **effects:** add oxabl_effects, the database effects and likely index per unit ([0d11099](https://github.com/oxabl-project/oxabl/commit/0d11099ad81f0c980040595c0c169547c1def77a))
* **effects:** strict ABL M4: call graph, database effects, callee summaries, DB001 and explain ([f68126d](https://github.com/oxabl-project/oxabl/commit/f68126d6b8d4f7718558a542abfdc90a43b7cf7e))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_flow bumped from 0.2.0 to 0.3.0
    * oxabl_index bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
    * oxabl_scope bumped from 0.1.0 to 0.2.0
  * dev-dependencies
    * oxabl_parser bumped from 2.0.0 to 3.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
