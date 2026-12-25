# Changelog

## [6.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v5.0.4...oxabl_formatter-v6.0.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))

### Features

* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* **formatter:** remove the space before a period, a comma and a block colon ([#965](https://github.com/oxabl-project/oxabl/issues/965)) ([c6247ff](https://github.com/oxabl-project/oxabl/commit/c6247fff83c02b9b05742d08f65fe22af89536d9))
* **parser:** model OPEN QUERY, and publish without a third test run ([#992](https://github.com/oxabl-project/oxabl/issues/992)) ([5479bfe](https://github.com/oxabl-project/oxabl/commit/5479bfe907d6184652c33e241c0b0a88be111e59))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))


### Bug Fixes

* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))


### Performance Improvements

* take back the slowdown of the new rules, and compare benchmarks before a merge ([#978](https://github.com/oxabl-project/oxabl/issues/978)) ([d0a88c9](https://github.com/oxabl-project/oxabl/commit/d0a88c9879666405e983a37869e30c407bf1503e))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 6.0.0 to 7.0.0

## [5.0.4](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v5.0.3...oxabl_formatter-v5.0.4) (2026-12-19)


### Bug Fixes

* **formatter:** keep the carriage returns inside a token that spans lines ([#940](https://github.com/oxabl-project/oxabl/issues/940)) ([83acb9b](https://github.com/oxabl-project/oxabl/commit/83acb9b68e3168766af2cf3d1fe95d894739647f))
* **formatter:** make two fuzz findings stable on the second pass ([#936](https://github.com/oxabl-project/oxabl/issues/936)) ([637d475](https://github.com/oxabl-project/oxabl/commit/637d475e172d8c0beb14bf2cfb9b2a74c92dcbd3))
* **parser:** accept seven legal ABL forms that the parser rejected ([#925](https://github.com/oxabl-project/oxabl/issues/925)) ([0ecb64a](https://github.com/oxabl-project/oxabl/commit/0ecb64a67fec131c8afea9cdea0ca62eaa518b4c))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_parser bumped from 8.0.3 to 9.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.2 to 6.0.0

## [5.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v5.0.2...oxabl_formatter-v5.0.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 8.0.2 to 8.0.3

## [5.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v5.0.1...oxabl_formatter-v5.0.2) (2026-12-06)


### Bug Fixes

* release blockers in format, lint, completion, references and the subtype index ([#882](https://github.com/oxabl-project/oxabl/issues/882)) ([1198e8d](https://github.com/oxabl-project/oxabl/commit/1198e8d799d13a38503c2d6d4108b55e160b00ce))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_parser bumped from 8.0.1 to 8.0.2
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.1 to 5.0.2

## [5.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v5.0.0...oxabl_formatter-v5.0.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_parser bumped from 8.0.0 to 8.0.1
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.0 to 5.0.1

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v4.0.0...oxabl_formatter-v5.0.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** source actions to fix keyword case and expand abbreviations ([#690](https://github.com/oxabl-project/oxabl/issues/690)) ([55e75ca](https://github.com/oxabl-project/oxabl/commit/55e75cadc42fdb34008fc268f4f481a462a5b31d))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **build:** cut dev debuginfo and merge integration test binaries ([#652](https://github.com/oxabl-project/oxabl/issues/652)) ([0842ecd](https://github.com/oxabl-project/oxabl/commit/0842ecdf704d93ca96c196398912e3c1b761a12e))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_parser bumped from 7.0.0 to 8.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 4.0.0 to 5.0.0

## [4.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v3.0.0...oxabl_formatter-v4.0.0) (2026-11-27)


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
    * oxabl_parser bumped from 6.0.0 to 7.0.0
    * oxabl_style bumped from 0.2.1 to 0.3.0
  * dev-dependencies
    * oxabl_lexer bumped from 3.0.0 to 4.0.0

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.1.3...oxabl_formatter-v3.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **lexer:** `TokenValue::String` is now only the normalized spelling of an escaped identifier. A string literal, a date constant and an include reference have `TokenValue::Text { start, end }`; read the text with `Token::text(source)`.

### Features

* **lsp:** format a selection ([#540](https://github.com/oxabl-project/oxabl/issues/540)) ([b1cedcb](https://github.com/oxabl-project/oxabl/commit/b1cedcbdcae6a809d11f9918358599e39ea60361))


### Performance Improvements

* **check:** index each file once for the run, and design one unit for each text ([#591](https://github.com/oxabl-project/oxabl/issues/591)) ([e0793f4](https://github.com/oxabl-project/oxabl/commit/e0793f470b87704020328d26fe4b495ab27d9cdb))
* **formatter:** lex the source once for the caller and once for the candidate ([#579](https://github.com/oxabl-project/oxabl/issues/579)) ([89ab4c3](https://github.com/oxabl-project/oxabl/commit/89ab4c3f60acee45e14890574eebdc5d6fdba1e5))
* **lexer:** keep the text of a literal as its place in the source ([#593](https://github.com/oxabl-project/oxabl/issues/593)) ([0f6ac35](https://github.com/oxabl-project/oxabl/commit/0f6ac35554c111b45456974eeb2e2152f4a97f46))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_parser bumped from 5.0.1 to 6.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 2.0.5 to 3.0.0

## [2.1.3](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.1.2...oxabl_formatter-v2.1.3) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
    * oxabl_parser bumped from 5.0.0 to 5.0.1

## [2.1.2](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.1.1...oxabl_formatter-v2.1.2) (2026-11-24)


### Bug Fixes

* **formatter:** stable output on bare CR and strings, property accessor indentation ([c4793ff](https://github.com/oxabl-project/oxabl/commit/c4793fff9494af8cf37623b00b134ce373318edf))
* **lint:** read date constants as DATE, accept converted INITIAL constants, and place LINT0004 findings ([1baf226](https://github.com/oxabl-project/oxabl/commit/1baf226acce5ae3a89372a1b45835e3f28b9776b))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
    * oxabl_parser bumped from 4.1.1 to 5.0.0

## [2.1.1](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.1.0...oxabl_formatter-v2.1.1) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
    * oxabl_parser bumped from 4.1.0 to 4.1.1

## [2.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.8...oxabl_formatter-v2.1.0) (2026-11-20)


### Features

* ABL document outline, and no-setup defaults for the editor ([375b8c4](https://github.com/oxabl-project/oxabl/commit/375b8c4704d4de20e8104c188fb0b9b7d6f2f855))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
    * oxabl_parser bumped from 4.0.5 to 4.1.0

## [2.0.8](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.7...oxabl_formatter-v2.0.8) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.4 to 4.0.5

## [2.0.7](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.6...oxabl_formatter-v2.0.7) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.3 to 4.0.4

## [2.0.6](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.5...oxabl_formatter-v2.0.6) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.2 to 4.0.3

## [2.0.5](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.4...oxabl_formatter-v2.0.5) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.1 to 4.0.2

## [2.0.4](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.3...oxabl_formatter-v2.0.4) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.0 to 4.0.1

## [2.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.2...oxabl_formatter-v2.0.3) (2026-11-06)


### Bug Fixes

* **cli:** user-facing gaps found while writing the user docs ([d34d5e7](https://github.com/oxabl-project/oxabl/commit/d34d5e790391fddecf68ced90ba79edd8c20e432))
* **cli:** words the formatter expands or inserts keep the case of the surrounding keywords under Preserve ([049abfe](https://github.com/oxabl-project/oxabl/commit/049abfe176da0ff00cc20c70d4d2c97e879d937e))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_parser bumped from 3.0.2 to 4.0.0
    * oxabl_style bumped from 0.2.0 to 0.2.1

## [2.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.1...oxabl_formatter-v2.0.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 3.0.1 to 3.0.2

## [2.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v2.0.0...oxabl_formatter-v2.0.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 3.0.0 to 3.0.1

## [2.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v1.0.3...oxabl_formatter-v2.0.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **lexer:** `oxabl_lexer::Kind` gains File, Total, Count, Average, Maximum, Minimum, SubTotal, SubCount, SubAverage, SubMaximum and SubMinimum; these words no longer lex as `Kind::Identifier`.

### Features

* **lexer:** lex FILE and the aggregate words as keywords ([8d3cde1](https://github.com/oxabl-project/oxabl/commit/8d3cde15d110bcc094910cdbc93c9e6e03e6e338))
* **scope:** strict-analysis M3: oxabl_scope, the LISTING harness, LK001-LK003 and TX001-TX005 ([d4779c9](https://github.com/oxabl-project/oxabl/commit/d4779c9f0ff420c55403a67b93c773dd24a4c6dd))


### Bug Fixes

* **formatter:** keep the spelling of PRINTER and the new format-option words used as names ([f431429](https://github.com/oxabl-project/oxabl/commit/f4314294bd515df4ffdd609e0ba251d04292fd4e))
* **formatter:** keep unreserved class names and recase every other keyword as before ([694ed0f](https://github.com/oxabl-project/oxabl/commit/694ed0fdcff5bfd777655998d6aaaaac180992e7))
* **formatter:** read IMPLEMENTS lists in one pass ([67949ec](https://github.com/oxabl-project/oxabl/commit/67949ec57142dcfab11aaed7fcc65fc0addd50f3))
* **formatter:** recase an unreserved keyword only where it is a keyword ([72753e0](https://github.com/oxabl-project/oxabl/commit/72753e05718f9b3a0b97a91a79ab7db1d712f880))
* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **parser:** keep parsing frame items after layout options ([ed6761d](https://github.com/oxabl-project/oxabl/commit/ed6761d1e56493ebe696fed4c83030c0ce58af92))
* UPDATE/SET frame fields, shared summaries in check --watch, rustdoc links ([bd0df69](https://github.com/oxabl-project/oxabl/commit/bd0df6971eb692a65dcbc18ac89c160319952a01))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
    * oxabl_parser bumped from 2.0.0 to 3.0.0

## [1.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v1.0.2...oxabl_formatter-v1.0.3) (2026-10-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 1.0.0 to 2.0.0
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_lexer bumped from 1.0.1 to 1.0.2
    * oxabl_parser bumped from 1.0.4 to 2.0.0

## [1.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v1.0.1...oxabl_formatter-v1.0.2) (2026-10-07)


### Bug Fixes

* **formatter:** anchor continuation indent on the statement's first line ([326d147](https://github.com/oxabl-project/oxabl/commit/326d1471f898c51be37451a8bdb41b5e314d8949)), closes [#199](https://github.com/oxabl-project/oxabl/issues/199)
* **formatter:** keep the column of a line holding a TAB in a string literal ([a54eebd](https://github.com/oxabl-project/oxabl/commit/a54eebdaa191e2eac41e4766e6b4d8d89c3c007b)), closes [#200](https://github.com/oxabl-project/oxabl/issues/200)
* **formatter:** keep the first-line comment of a file at column zero ([8e65683](https://github.com/oxabl-project/oxabl/commit/8e65683c1fb0fb050fe10362c226e83b1756dfb3)), closes [#204](https://github.com/oxabl-project/oxabl/issues/204)
* **formatter:** nest a statement after WHEN ... THEN or OTHERWISE one level ([6213a62](https://github.com/oxabl-project/oxabl/commit/6213a62c5b172bc62c8c1071a237174a4443db6b)), closes [#203](https://github.com/oxabl-project/oxabl/issues/203)
* **formatter:** restore idempotency and value preservation, and fix four indent bugs ([1ba5c2f](https://github.com/oxabl-project/oxabl/commit/1ba5c2f20790e4aa90ec92fc8b500b9cd880616b))
* **parser:** give CATCH and FINALLY blocks their real source span ([5c9013e](https://github.com/oxabl-project/oxabl/commit/5c9013e70e389863a5ecd4d6d08bc36fb7226109)), closes [#201](https://github.com/oxabl-project/oxabl/issues/201)
* **parser:** skip the FIELDS and EXCEPT phrase of a FOR EACH record ([db20011](https://github.com/oxabl-project/oxabl/commit/db200111d5160a37fca21acc4f2f8a2db526451e)), closes [#202](https://github.com/oxabl-project/oxabl/issues/202)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 1.0.3 to 1.0.4

## [1.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v1.0.0...oxabl_formatter-v1.0.1) (2026-09-21)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 1.0.2 to 1.0.3

## [1.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v0.1.2...oxabl_formatter-v1.0.0) (2026-08-14)


### ⚠ BREAKING CHANGES

* **api:** `oxabl::parse`, `oxabl::analyze`, `oxabl::analyze_with_fs`, and `oxabl_formatter::format_source` are deprecated in favor of their `try_*` siblings. They still compile and behave identically; callers denying deprecation warnings will need to migrate or allow them.

### Features

* **api:** format_source() convenience and a streaming lexer iterator ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#116](https://github.com/oxabl-project/oxabl/issues/116)) ([f285ca0](https://github.com/oxabl-project/oxabl/commit/f285ca096b6575df560b3216d3f2f4a855101c61))
* **api:** panic-safe parse, analyze, and format entry points, and browser crash recovery ([#135](https://github.com/oxabl-project/oxabl/issues/135)) ([2e87258](https://github.com/oxabl-project/oxabl/commit/2e8725842c6ed1266607b36023a6b58f4c289ad0))
* **cli:** oxabl format CLI + oxabl.toml [workspace.style] discovery (Track B slice 4) ([#94](https://github.com/oxabl-project/oxabl/issues/94)) ([a290fed](https://github.com/oxabl-project/oxabl/commit/a290fedee88b31e21e668b992c35a494428df39a))
* **formatter:** oxabl_formatter layout engine (Track B slice 3) ([#93](https://github.com/oxabl-project/oxabl/issues/93)) ([11a9659](https://github.com/oxabl-project/oxabl/commit/11a9659afd5e62912a34fba93b8945b92a033219))


### Bug Fixes

* credit table reads in buffer, empty-table, and query forms ([#130](https://github.com/oxabl-project/oxabl/issues/130)) ([#138](https://github.com/oxabl-project/oxabl/issues/138)) ([6e39138](https://github.com/oxabl-project/oxabl/commit/6e3913885f513af727b1aee14973ff7936518132))
* **formatter:** keep wrapped multi-line branch at continuation indent ([#98](https://github.com/oxabl-project/oxabl/issues/98)) ([#99](https://github.com/oxabl-project/oxabl/issues/99)) ([2cd193c](https://github.com/oxabl-project/oxabl/commit/2cd193ca5be0840b03559c945947a9c15839af74))
* **formatter:** leave lines that begin inside a multi-line token verbatim ([#96](https://github.com/oxabl-project/oxabl/issues/96)) ([b0de2d3](https://github.com/oxabl-project/oxabl/commit/b0de2d306a592fa44f773dea0dee3dbb78ca3fd7))
* **parser:** stamp full-extent spans on IF/ELSE block branches ([#97](https://github.com/oxabl-project/oxabl/issues/97)) ([6ed9268](https://github.com/oxabl-project/oxabl/commit/6ed926825b5cb44cd7aa2cbed2ef4d622d413186))
* stop three lint rules reporting variables that unmodelled statements touch ([#137](https://github.com/oxabl-project/oxabl/issues/137)) ([28c0a1e](https://github.com/oxabl-project/oxabl/commit/28c0a1e92950596d815acbb654c871036c4ed6b1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 1.0.1 to 1.0.2
    * oxabl_style bumped from 0.1.0 to 0.2.0
