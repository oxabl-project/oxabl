# Changelog

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.6.0...oxabl_scope-v0.7.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996))
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **lint:** find more true lock, handle and loop defects in the strict rules ([#961](https://github.com/oxabl-project/oxabl/issues/961)) ([42dd205](https://github.com/oxabl-project/oxabl/commit/42dd205726304c8d9e75b1b85fa68cec3ea0831b))
* **parser:** model OPEN QUERY, and publish without a third test run ([#992](https://github.com/oxabl-project/oxabl/issues/992)) ([5479bfe](https://github.com/oxabl-project/oxabl/commit/5479bfe907d6184652c33e241c0b0a88be111e59))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988)) ([2787899](https://github.com/oxabl-project/oxabl/commit/278789937c7b20ed893b118526b6d8ae36a690de))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987)) ([853adcf](https://github.com/oxabl-project/oxabl/commit/853adcf1a473e244e4c3c980239d8ea62a8e15e7))


### Bug Fixes

* **parser:** accept more forms, end a token slice, refuse a misplaced colon ([#950](https://github.com/oxabl-project/oxabl/issues/950)) ([c841bd4](https://github.com/oxabl-project/oxabl/commit/c841bd466f09aa5aa00597b5c1cf39b30475cef0))
* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))
* read nested references, unseen qualifiers and the fields that forms name ([#964](https://github.com/oxabl-project/oxabl/issues/964)) ([b4049e0](https://github.com/oxabl-project/oxabl/commit/b4049e06f5b718dade836bd3814bc8c63c3ca06a))


### Performance Improvements

* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_flow bumped from 0.7.4 to 0.8.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
  * dev-dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.5.3...oxabl_scope-v0.6.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **deps:** move to string_cache 0.11, which keeps pointer provenance ([#941](https://github.com/oxabl-project/oxabl/issues/941))
* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.

### Features

* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))


### Bug Fixes

* **deps:** move to string_cache 0.11, which keeps pointer provenance ([#941](https://github.com/oxabl-project/oxabl/issues/941)) ([421b180](https://github.com/oxabl-project/oxabl/commit/421b1802ec24f4f382383e1c612458c7370df945))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.3 to 0.7.4
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0
  * dev-dependencies
    * oxabl_parser bumped from 8.0.3 to 9.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0

## [0.5.3](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.5.2...oxabl_scope-v0.5.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.2 to 0.7.3
    * oxabl_schema bumped from 0.8.2 to 0.8.3
  * dev-dependencies
    * oxabl_parser bumped from 8.0.2 to 8.0.3
    * oxabl_schema bumped from 0.8.2 to 0.8.3

## [0.5.2](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.5.1...oxabl_scope-v0.5.2) (2026-12-06)


### Bug Fixes

* release blockers in format, lint, completion, references and the subtype index ([#882](https://github.com/oxabl-project/oxabl/issues/882)) ([1198e8d](https://github.com/oxabl-project/oxabl/commit/1198e8d799d13a38503c2d6d4108b55e160b00ce))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_flow bumped from 0.7.1 to 0.7.2
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_schema bumped from 0.8.1 to 0.8.2
  * dev-dependencies
    * oxabl_parser bumped from 8.0.1 to 8.0.2
    * oxabl_schema bumped from 0.8.1 to 0.8.2

## [0.5.1](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.5.0...oxabl_scope-v0.5.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.0 to 0.7.1
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.8.0 to 0.8.1
  * dev-dependencies
    * oxabl_parser bumped from 8.0.0 to 8.0.1
    * oxabl_schema bumped from 0.8.0 to 0.8.1

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.4.0...oxabl_scope-v0.5.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
  * dev-dependencies
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.3.2...oxabl_scope-v0.4.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_flow bumped from 0.5.2 to 0.6.0
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0
  * dev-dependencies
    * oxabl_parser bumped from 6.0.0 to 7.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0

## [0.3.2](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.3.1...oxabl_scope-v0.3.2) (2026-11-27)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_flow bumped from 0.5.1 to 0.5.2
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2
  * dev-dependencies
    * oxabl_parser bumped from 5.0.1 to 6.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.3.0...oxabl_scope-v0.3.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.5.0 to 0.5.1
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
    * oxabl_schema bumped from 0.6.0 to 0.6.1
  * dev-dependencies
    * oxabl_parser bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.6.0 to 0.6.1

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.10...oxabl_scope-v0.3.0) (2026-11-24)


### ⚠ BREAKING CHANGES

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB

### Features

* **lsp:** inlay hints for locks, index, buffer scope and transactions ([5358467](https://github.com/oxabl-project/oxabl/commit/535846717f49af4de07e31280201cd7f76de8cbd))
* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB ([8e14ef7](https://github.com/oxabl-project/oxabl/commit/8e14ef72ecfac9f8e8d32b62ad5f5aba847158eb))


### Bug Fixes

* **lint:** read date constants as DATE, accept converted INITIAL constants, and place LINT0004 findings ([1baf226](https://github.com/oxabl-project/oxabl/commit/1baf226acce5ae3a89372a1b45835e3f28b9776b))
* **scope:** the effects of a statement on an inherited buffer or temp-table are attributed ([c27d9e2](https://github.com/oxabl-project/oxabl/commit/c27d9e2c3663a7226f33bbc5ee92398a90f4a3dc))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_flow bumped from 0.4.1 to 0.5.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
    * oxabl_schema bumped from 0.5.0 to 0.6.0
  * dev-dependencies
    * oxabl_parser bumped from 4.1.1 to 5.0.0
    * oxabl_schema bumped from 0.5.0 to 0.6.0

## [0.2.10](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.9...oxabl_scope-v0.2.10) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.4.0 to 0.4.1
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
    * oxabl_schema bumped from 0.4.7 to 0.5.0
  * dev-dependencies
    * oxabl_parser bumped from 4.1.0 to 4.1.1
    * oxabl_schema bumped from 0.4.7 to 0.5.0

## [0.2.9](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.8...oxabl_scope-v0.2.9) (2026-11-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_flow bumped from 0.3.8 to 0.4.0
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
    * oxabl_schema bumped from 0.4.6 to 0.4.7
  * dev-dependencies
    * oxabl_parser bumped from 4.0.5 to 4.1.0
    * oxabl_schema bumped from 0.4.6 to 0.4.7

## [0.2.8](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.7...oxabl_scope-v0.2.8) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.7 to 0.3.8
    * oxabl_schema bumped from 0.4.5 to 0.4.6
  * dev-dependencies
    * oxabl_parser bumped from 4.0.4 to 4.0.5
    * oxabl_schema bumped from 0.4.5 to 0.4.6

## [0.2.7](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.6...oxabl_scope-v0.2.7) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.6 to 0.3.7
  * dev-dependencies
    * oxabl_parser bumped from 4.0.3 to 4.0.4

## [0.2.6](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.5...oxabl_scope-v0.2.6) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.5 to 0.3.6
    * oxabl_schema bumped from 0.4.4 to 0.4.5
  * dev-dependencies
    * oxabl_parser bumped from 4.0.2 to 4.0.3
    * oxabl_schema bumped from 0.4.4 to 0.4.5

## [0.2.5](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.4...oxabl_scope-v0.2.5) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.4 to 0.3.5
  * dev-dependencies
    * oxabl_parser bumped from 4.0.1 to 4.0.2

## [0.2.4](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.3...oxabl_scope-v0.2.4) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.3 to 0.3.4
    * oxabl_schema bumped from 0.4.3 to 0.4.4
  * dev-dependencies
    * oxabl_parser bumped from 4.0.0 to 4.0.1
    * oxabl_schema bumped from 0.4.3 to 0.4.4

## [0.2.3](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.2...oxabl_scope-v0.2.3) (2026-11-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_flow bumped from 0.3.2 to 0.3.3
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_schema bumped from 0.4.2 to 0.4.3
  * dev-dependencies
    * oxabl_parser bumped from 3.0.2 to 4.0.0
    * oxabl_schema bumped from 0.4.2 to 0.4.3

## [0.2.2](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.1...oxabl_scope-v0.2.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.1 to 0.3.2
    * oxabl_schema bumped from 0.4.1 to 0.4.2
  * dev-dependencies
    * oxabl_parser bumped from 3.0.1 to 3.0.2
    * oxabl_schema bumped from 0.4.1 to 0.4.2

## [0.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.2.0...oxabl_scope-v0.2.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.0 to 0.3.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1
  * dev-dependencies
    * oxabl_parser bumped from 3.0.0 to 3.0.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.1.0...oxabl_scope-v0.2.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **parser:** `StreamOperation::From` and `StreamOperation::To` now carry a `StreamTarget` instead of an `Expression`; the new `StreamTarget::FileName` holds the bare file name.
* **scope:** `oxabl_semantic::AnalysisContext` has a new public field, `elided_includes`, so a struct literal of it no longer compiles. Build it with `AnalysisContext::new` and `with_elided_includes`.
* **lexer:** `oxabl_lexer::Kind` gains File, Total, Count, Average, Maximum, Minimum, SubTotal, SubCount, SubAverage, SubMaximum and SubMinimum; these words no longer lex as `Kind::Identifier`.

### Features

* **effects:** strict ABL M4: call graph, database effects, callee summaries, DB001 and explain ([f68126d](https://github.com/oxabl-project/oxabl/commit/f68126d6b8d4f7718558a542abfdc90a43b7cf7e))
* **lexer:** lex FILE and the aggregate words as keywords ([8d3cde1](https://github.com/oxabl-project/oxabl/commit/8d3cde15d110bcc094910cdbc93c9e6e03e6e338))
* **nulls:** strict ABL M5: oxabl_nulls, NL001, NL002 and NL003 ([906d636](https://github.com/oxabl-project/oxabl/commit/906d636b6a35509bce15cb92cda5aefda72dd527))
* **scope:** add oxabl_scope, the compiler's buffer scopes, transaction blocks and locks per unit ([cebe727](https://github.com/oxabl-project/oxabl/commit/cebe727b779e8d0806aa41e60d2968f56ed0cca6))
* **scope:** check the scope engine against COMPILE ... LISTING output ([19f0ae2](https://github.com/oxabl-project/oxabl/commit/19f0ae2d57391ee48d79c747f1a7b81aa9cafe33))
* **scope:** expose database updates and analyse over a prebuilt flow graph ([773f731](https://github.com/oxabl-project/oxabl/commit/773f731782d3f0970557c4cab6a4c0d5af779a07))
* **scope:** expose the resolved buffer references, with whether each names a field ([d725929](https://github.com/oxabl-project/oxabl/commit/d72592926ffb170a1903abba7074563d199ea1f1))
* **scope:** record the table of each record read ([3339571](https://github.com/oxabl-project/oxabl/commit/333957195343ea7c7f693bc4fc5cdda97749a3d8))
* **scope:** strict-analysis M3: oxabl_scope, the LISTING harness, LK001-LK003 and TX001-TX005 ([d4779c9](https://github.com/oxabl-project/oxabl/commit/d4779c9f0ff420c55403a67b93c773dd24a4c6dd))


### Bug Fixes

* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **parser:** read an unquoted OUTPUT/INPUT file name as a name ([130d384](https://github.com/oxabl-project/oxabl/commit/130d384c83d7e61c4840cecb2f155b5d0c70b680))
* **parser:** unquoted stream file names and MESSAGE UPDATE fields ([06c823c](https://github.com/oxabl-project/oxabl/commit/06c823cc47c388bbbcf63639cb32a3e8889e9a45))
* **scope:** count the screen form of ASSIGN and read written in execution order ([bf95fb7](https://github.com/oxabl-project/oxabl/commit/bf95fb795baf4e35355ee3b336d489ca6b5ca2bb))
* **scope:** label an opaque or passing reference in another routine by what it is ([ef972fc](https://github.com/oxabl-project/oxabl/commit/ef972fcb3ebdab5c4bf7c53085d77d301770d8df))
* **scope:** let an include that did not arrive between statements hide a write or a release ([5afe7fd](https://github.com/oxabl-project/oxabl/commit/5afe7fd02ac03eb367e9b5cf08318325605f2575))
* **scope:** mark a reference in an unknown statement form as opaque for temp-tables too ([d911d47](https://github.com/oxabl-project/oxabl/commit/d911d473d4d41007f4e292cdf597e44c49b1fe59))
* **scope:** pair a listing path that starts with .. with the resolved path ([eb9cdcb](https://github.com/oxabl-project/oxabl/commit/eb9cdcbfaa31fe98adb812d2a4427e13b97ee9f7))
* **scope:** pair LISTING blocks by the end of the file path ([8965d2d](https://github.com/oxabl-project/oxabl/commit/8965d2d115bf1e3673a1e33c777184d3492ed78a))
* **scope:** read `+` as an operator in the screen form of ASSIGN ([8e04b5d](https://github.com/oxabl-project/oxabl/commit/8e04b5d0fd6881626cd063af8e8adb8e8d977cbb))
* **scope:** read a file name as no record reference ([0d36d78](https://github.com/oxabl-project/oxabl/commit/0d36d7881db1e0d6a05551e9a071fe2ea647b4fa))
* **scope:** read a lock that unexpanded text may hide as Unknown ([ca9caae](https://github.com/oxabl-project/oxabl/commit/ca9caae9d8ed232f1a64271222b2fac34c58813e))


### Performance Improvements

* **flow:** read block headers from the parser's tokens ([a1a0f78](https://github.com/oxabl-project/oxabl/commit/a1a0f78a8215fd984637c916ea2b939c2f87822d))
* **lint:** build the CFGs once for the scope and handle analyses ([b72e92a](https://github.com/oxabl-project/oxabl/commit/b72e92a3a3bab5b0f7fea6a9a1fcf2eeba79a1c7))
* **scope:** fold a reference's words only when it is kept ([45538a6](https://github.com/oxabl-project/oxabl/commit/45538a68193892eab2b917c7a0bc291f8e61e0d9))
* **scope:** index field names for the exact searches of a bare field ([a2f25e4](https://github.com/oxabl-project/oxabl/commit/a2f25e40d04f30eb39289b966aa1af79cd2d8aaa))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_flow bumped from 0.2.0 to 0.3.0
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
  * dev-dependencies
    * oxabl_parser bumped from 2.0.0 to 3.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
