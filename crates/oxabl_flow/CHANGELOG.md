# Changelog

## [0.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.7.4...oxabl_flow-v0.8.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **parser:** model OPEN QUERY, and publish without a third test run ([#992](https://github.com/oxabl-project/oxabl/issues/992)) ([5479bfe](https://github.com/oxabl-project/oxabl/commit/5479bfe907d6184652c33e241c0b0a88be111e59))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))


### Bug Fixes

* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
  * dev-dependencies
    * oxabl_parser bumped from 9.0.0 to 10.0.0

## [0.7.4](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.7.3...oxabl_flow-v0.7.4) (2026-12-19)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
  * dev-dependencies
    * oxabl_parser bumped from 8.0.3 to 9.0.0

## [0.7.3](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.7.2...oxabl_flow-v0.7.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_parser bumped from 8.0.2 to 8.0.3

## [0.7.2](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.7.1...oxabl_flow-v0.7.2) (2026-12-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
  * dev-dependencies
    * oxabl_parser bumped from 8.0.1 to 8.0.2

## [0.7.1](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.7.0...oxabl_flow-v0.7.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
  * dev-dependencies
    * oxabl_parser bumped from 8.0.0 to 8.0.1

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.6.0...oxabl_flow-v0.7.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_parser bumped from 7.0.0 to 8.0.0

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.5.2...oxabl_flow-v0.6.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
  * dev-dependencies
    * oxabl_parser bumped from 6.0.0 to 7.0.0

## [0.5.2](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.5.1...oxabl_flow-v0.5.2) (2026-11-27)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
  * dev-dependencies
    * oxabl_parser bumped from 5.0.1 to 6.0.0

## [0.5.1](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.5.0...oxabl_flow-v0.5.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
  * dev-dependencies
    * oxabl_parser bumped from 5.0.0 to 5.0.1

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.4.1...oxabl_flow-v0.5.0) (2026-11-24)


### ⚠ BREAKING CHANGES

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB

### Features

* **lsp:** related locations on unknown-value and handle-leak diagnostics ([2bd42ec](https://github.com/oxabl-project/oxabl/commit/2bd42ec174d6051e58327e78277516accbdb172b))
* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB ([8e14ef7](https://github.com/oxabl-project/oxabl/commit/8e14ef72ecfac9f8e8d32b62ad5f5aba847158eb))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
  * dev-dependencies
    * oxabl_parser bumped from 4.1.1 to 5.0.0

## [0.4.1](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.4.0...oxabl_flow-v0.4.1) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
  * dev-dependencies
    * oxabl_parser bumped from 4.1.0 to 4.1.1

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.8...oxabl_flow-v0.4.0) (2026-11-20)


### Features

* ABL document outline, and no-setup defaults for the editor ([375b8c4](https://github.com/oxabl-project/oxabl/commit/375b8c4704d4de20e8104c188fb0b9b7d6f2f855))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
  * dev-dependencies
    * oxabl_parser bumped from 4.0.5 to 4.1.0

## [0.3.8](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.7...oxabl_flow-v0.3.8) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_parser bumped from 4.0.4 to 4.0.5

## [0.3.7](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.6...oxabl_flow-v0.3.7) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_parser bumped from 4.0.3 to 4.0.4

## [0.3.6](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.5...oxabl_flow-v0.3.6) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_parser bumped from 4.0.2 to 4.0.3

## [0.3.5](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.4...oxabl_flow-v0.3.5) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_parser bumped from 4.0.1 to 4.0.2

## [0.3.4](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.3...oxabl_flow-v0.3.4) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_parser bumped from 4.0.0 to 4.0.1

## [0.3.3](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.2...oxabl_flow-v0.3.3) (2026-11-06)


### Performance Improvements

* **nulls:** reuse fact buffers in the dataflow solver ([7425896](https://github.com/oxabl-project/oxabl/commit/7425896f545d730499e0ad0cddc8c8f93e89dfa1))
* **pipeline:** build TX004's workspace summaries on all cores ([75d9f8e](https://github.com/oxabl-project/oxabl/commit/75d9f8e1bc29a50364db54900c7161e53680dcb6))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
  * dev-dependencies
    * oxabl_parser bumped from 3.0.2 to 4.0.0

## [0.3.2](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.1...oxabl_flow-v0.3.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_parser bumped from 3.0.1 to 3.0.2

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.3.0...oxabl_flow-v0.3.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_parser bumped from 3.0.0 to 3.0.1

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.2.0...oxabl_flow-v0.3.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **parser:** StatementKind::Message gains a fields field.
* **parser:** StatementKind has a new WaitFor variant; WAIT-FOR no longer parses to Skipped.
* **parser:** StatementKind has a new Apply variant; APPLY no longer parses to Skipped.
* **parser:** StatementKind has new Enable, Disable, Hide and View variants; those statements no longer parse to Skipped.
* **parser:** StatementKind has new Update and Set variants; UPDATE and SET no longer parse to Skipped.
* **parser:** StatementKind has new Form and DefineWidget variants and SymbolKind has a new Widget variant; FORM and static widget definitions no longer parse to Skipped.
* **parser:** StatementKind has new Pause, Down and Up variants; PAUSE, DOWN and UP no longer parse to Skipped.
* **parser:** StatementKind has new Export and Import variants; EXPORT and IMPORT no longer parse to Skipped.
* **parser:** StatementKind has a new Put variant; PUT no longer parses to Skipped.
* **parser:** new `StatementKind::ReleaseObject` and
* **parser:** `StatementKind::Do`, `Repeat` and `ForEach` have a new
* **parser:** StatementKind has a new VariableDeclarationList variant, so exhaustive matches on StatementKind must handle it.
* **lint:** StatementKind::Procedure gains an is_prototype field.

### Features

* **nulls:** strict ABL M5: oxabl_nulls, NL001, NL002 and NL003 ([906d636](https://github.com/oxabl-project/oxabl/commit/906d636b6a35509bce15cb92cda5aefda72dd527))
* **parser:** accept USING-imported keyword class names and OE12 VAR lists ([498faa2](https://github.com/oxabl-project/oxabl/commit/498faa2a248db29222384e7735c1aa6ccbe70f57))
* **parser:** declare the AS/LIKE field of a MESSAGE SET/UPDATE phrase ([72b77a3](https://github.com/oxabl-project/oxabl/commit/72b77a306d99c7b46e3445d515a3cd5ce2d11789))
* **parser:** head-parse APPLY ([ef487a1](https://github.com/oxabl-project/oxabl/commit/ef487a1f35ab24a6f90973a304e242101c8e9957)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse ENABLE, DISABLE, HIDE and VIEW ([d983d80](https://github.com/oxabl-project/oxabl/commit/d983d80ca20ccc87d952289215f20e47bd059980)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse EXPORT and IMPORT ([59f6c2c](https://github.com/oxabl-project/oxabl/commit/59f6c2c074d9d2a0f2f2038e60d171e48532f1e3)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse FORM and declare static widgets ([27d2c24](https://github.com/oxabl-project/oxabl/commit/27d2c2487060f605c4f7b042fb12e5a27f62b7a8)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse PAUSE, DOWN and UP ([b16c0eb](https://github.com/oxabl-project/oxabl/commit/b16c0ebab1fb7a91a4db041b9f7ae6e5198c46e2)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse PUT and trim the harvest of OS-* file statements ([ba9faee](https://github.com/oxabl-project/oxabl/commit/ba9faeef75aa39f3b549c9c13b7ae2b2580f2801)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse UPDATE and SET ([c2882f4](https://github.com/oxabl-project/oxabl/commit/c2882f45a574bdb676c110a4be0fe8372856a77c)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse WAIT-FOR ([7179cea](https://github.com/oxabl-project/oxabl/commit/7179cea2f0c45f2afa8dd852a4671cc020d5cf07)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** model the handle-lifetime statements ([86c7938](https://github.com/oxabl-project/oxabl/commit/86c793879ff33e210d4253563aaa8af1dee90b9d))
* **scope:** strict-analysis M3: oxabl_scope, the LISTING harness, LK001-LK003 and TX001-TX005 ([d4779c9](https://github.com/oxabl-project/oxabl/commit/d4779c9f0ff420c55403a67b93c773dd24a4c6dd))


### Bug Fixes

* **flow:** end the dataflow solve at loop heads and bound its work ([cecbfb1](https://github.com/oxabl-project/oxabl/commit/cecbfb1a2aeddc68dbec1ce2a72ac652ed141b3c))
* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **lint:** skip CATCH variables and EXTERNAL/IN procedure parameters in unused-variable ([0ac00a2](https://github.com/oxabl-project/oxabl/commit/0ac00a2b5f2ec41d27011a300430569310a68a5f)), closes [#195](https://github.com/oxabl-project/oxabl/issues/195) [#196](https://github.com/oxabl-project/oxabl/issues/196)
* **parser:** keep the expression of a block header ON phrase action ([c930ea0](https://github.com/oxabl-project/oxabl/commit/c930ea016dcb12e644b3df2a34ed3baf7154f6f0)), closes [#226](https://github.com/oxabl-project/oxabl/issues/226)
* **parser:** unquoted stream file names and MESSAGE UPDATE fields ([06c823c](https://github.com/oxabl-project/oxabl/commit/06c823cc47c388bbbcf63639cb32a3e8889e9a45))
* sweep of 25 open parser, semantic, lint and schema issues ([f01fcce](https://github.com/oxabl-project/oxabl/commit/f01fcce408f13c4c20050f712a683435b57a4a46))


### Performance Improvements

* **flow:** charge dataflow visits by the work of their fact ([65fdbe4](https://github.com/oxabl-project/oxabl/commit/65fdbe4537a8bfc7ef08e9e5796371a3bb64779d))
* **flow:** read block headers from the parser's tokens ([a1a0f78](https://github.com/oxabl-project/oxabl/commit/a1a0f78a8215fd984637c916ea2b939c2f87822d))
* **nulls:** bound the work of the null analyses ([edbd5cb](https://github.com/oxabl-project/oxabl/commit/edbd5cb128509b93fd3f51dee3a939430055b3b2))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
  * dev-dependencies
    * oxabl_parser bumped from 2.0.0 to 3.0.0

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.1.0...oxabl_flow-v0.2.0) (2026-10-14)


### Features

* **flow:** add oxabl_flow, control-flow graphs with ABL block semantics ([99977ee](https://github.com/oxabl-project/oxabl/commit/99977ee8eda92cbfbe3332c150f5981809d46889))
* **flow:** record the buffers a FOR or DO FOR block scopes ([9f04702](https://github.com/oxabl-project/oxabl/commit/9f047029d4d208c3b4e88e3e668760ef5bd3dd10))


### Bug Fixes

* **flow:** keep both outcomes of an action-less UNDO, raise for UNDO values ([7b9193c](https://github.com/oxabl-project/oxabl/commit/7b9193cf464434f6a434570cc77b4f1b10290c5b))
* **flow:** model STOP from STOP-AFTER, calls and lock waits ([9afae86](https://github.com/oxabl-project/oxabl/commit/9afae862ffb1cf3e3794a6ca6189fc87aa316279))
* **flow:** run FOR FIRST and FOR LAST once ([7103b04](https://github.com/oxabl-project/oxabl/commit/7103b04def094fbf0de8fd9c110ea6eb23ea26dc))
* **flow:** send every UNDO statement through the undo path ([c7deaf5](https://github.com/oxabl-project/oxabl/commit/c7deaf5de47ea44024a12932df89ce86cc1038e0))
* **parser:** parse UNDO, RETURN NO-APPLY ([5e03314](https://github.com/oxabl-project/oxabl/commit/5e033140b2d22fc496eee5dc4fd04e6396e137d3))


### Performance Improvements

* **lint:** build one unit and solve once per block for LINT0005 ([4d61b17](https://github.com/oxabl-project/oxabl/commit/4d61b17c80287480aea40a417bc7e4bd93c60c84))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 1.0.0 to 2.0.0
    * oxabl_lexer bumped from 1.0.1 to 1.0.2
  * dev-dependencies
    * oxabl_parser bumped from 1.0.4 to 2.0.0
