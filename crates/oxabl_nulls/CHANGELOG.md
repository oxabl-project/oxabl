# Changelog

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.6.0...oxabl_nulls-v0.7.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.

### Features

* **lint:** report unsafe database writes and broken class contracts ([#971](https://github.com/oxabl-project/oxabl/issues/971)) ([09121a3](https://github.com/oxabl-project/oxabl/commit/09121a352e32ee53519985529f59b921a7b06c8b))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997)) ([a01e209](https://github.com/oxabl-project/oxabl/commit/a01e209baafbe64448ea85a0eeb08f6da97728f6))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))


### Bug Fixes

* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_flow bumped from 0.7.4 to 0.8.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_scope bumped from 0.6.0 to 0.7.0
  * dev-dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.5.3...oxabl_nulls-v0.6.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **deps:** move to string_cache 0.11, which keeps pointer provenance ([#941](https://github.com/oxabl-project/oxabl/issues/941))

### Bug Fixes

* **deps:** move to string_cache 0.11, which keeps pointer provenance ([#941](https://github.com/oxabl-project/oxabl/issues/941)) ([421b180](https://github.com/oxabl-project/oxabl/commit/421b1802ec24f4f382383e1c612458c7370df945))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.3 to 0.7.4
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0
    * oxabl_scope bumped from 0.5.3 to 0.6.0
  * dev-dependencies
    * oxabl_parser bumped from 8.0.3 to 9.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0

## [0.5.3](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.5.2...oxabl_nulls-v0.5.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.2 to 0.7.3
    * oxabl_schema bumped from 0.8.2 to 0.8.3
    * oxabl_scope bumped from 0.5.2 to 0.5.3
  * dev-dependencies
    * oxabl_parser bumped from 8.0.2 to 8.0.3
    * oxabl_schema bumped from 0.8.2 to 0.8.3

## [0.5.2](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.5.1...oxabl_nulls-v0.5.2) (2026-12-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_flow bumped from 0.7.1 to 0.7.2
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_schema bumped from 0.8.1 to 0.8.2
    * oxabl_scope bumped from 0.5.1 to 0.5.2
  * dev-dependencies
    * oxabl_parser bumped from 8.0.1 to 8.0.2
    * oxabl_schema bumped from 0.8.1 to 0.8.2

## [0.5.1](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.5.0...oxabl_nulls-v0.5.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.0 to 0.7.1
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.8.0 to 0.8.1
    * oxabl_scope bumped from 0.5.0 to 0.5.1
  * dev-dependencies
    * oxabl_parser bumped from 8.0.0 to 8.0.1
    * oxabl_schema bumped from 0.8.0 to 0.8.1

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.4.0...oxabl_nulls-v0.5.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649)) ([ee0bbc3](https://github.com/oxabl-project/oxabl/commit/ee0bbc316e17d84fdf38b45f2b4dfdcace6c0caf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_scope bumped from 0.4.0 to 0.5.0
  * dev-dependencies
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.3.2...oxabl_nulls-v0.4.0) (2026-11-27)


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
    * oxabl_scope bumped from 0.3.2 to 0.4.0
  * dev-dependencies
    * oxabl_parser bumped from 6.0.0 to 7.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0

## [0.3.2](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.3.1...oxabl_nulls-v0.3.2) (2026-11-27)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_flow bumped from 0.5.1 to 0.5.2
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2
    * oxabl_scope bumped from 0.3.1 to 0.3.2
  * dev-dependencies
    * oxabl_parser bumped from 5.0.1 to 6.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.3.0...oxabl_nulls-v0.3.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.5.0 to 0.5.1
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
    * oxabl_schema bumped from 0.6.0 to 0.6.1
    * oxabl_scope bumped from 0.3.0 to 0.3.1
  * dev-dependencies
    * oxabl_parser bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.6.0 to 0.6.1

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.10...oxabl_nulls-v0.3.0) (2026-11-24)


### ⚠ BREAKING CHANGES

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB

### Features

* **lsp:** related locations on unknown-value and handle-leak diagnostics ([2bd42ec](https://github.com/oxabl-project/oxabl/commit/2bd42ec174d6051e58327e78277516accbdb172b))
* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB ([8e14ef7](https://github.com/oxabl-project/oxabl/commit/8e14ef72ecfac9f8e8d32b62ad5f5aba847158eb))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_flow bumped from 0.4.1 to 0.5.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
    * oxabl_schema bumped from 0.5.0 to 0.6.0
    * oxabl_scope bumped from 0.2.10 to 0.3.0
  * dev-dependencies
    * oxabl_parser bumped from 4.1.1 to 5.0.0
    * oxabl_schema bumped from 0.5.0 to 0.6.0

## [0.2.10](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.9...oxabl_nulls-v0.2.10) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.4.0 to 0.4.1
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
    * oxabl_schema bumped from 0.4.7 to 0.5.0
    * oxabl_scope bumped from 0.2.9 to 0.2.10
  * dev-dependencies
    * oxabl_parser bumped from 4.1.0 to 4.1.1
    * oxabl_schema bumped from 0.4.7 to 0.5.0

## [0.2.9](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.8...oxabl_nulls-v0.2.9) (2026-11-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_flow bumped from 0.3.8 to 0.4.0
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
    * oxabl_schema bumped from 0.4.6 to 0.4.7
    * oxabl_scope bumped from 0.2.8 to 0.2.9
  * dev-dependencies
    * oxabl_parser bumped from 4.0.5 to 4.1.0
    * oxabl_schema bumped from 0.4.6 to 0.4.7

## [0.2.8](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.7...oxabl_nulls-v0.2.8) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.7 to 0.3.8
    * oxabl_schema bumped from 0.4.5 to 0.4.6
    * oxabl_scope bumped from 0.2.7 to 0.2.8
  * dev-dependencies
    * oxabl_parser bumped from 4.0.4 to 4.0.5
    * oxabl_schema bumped from 0.4.5 to 0.4.6

## [0.2.7](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.6...oxabl_nulls-v0.2.7) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.6 to 0.3.7
    * oxabl_scope bumped from 0.2.6 to 0.2.7
  * dev-dependencies
    * oxabl_parser bumped from 4.0.3 to 4.0.4

## [0.2.6](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.5...oxabl_nulls-v0.2.6) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.5 to 0.3.6
    * oxabl_schema bumped from 0.4.4 to 0.4.5
    * oxabl_scope bumped from 0.2.5 to 0.2.6
  * dev-dependencies
    * oxabl_parser bumped from 4.0.2 to 4.0.3
    * oxabl_schema bumped from 0.4.4 to 0.4.5

## [0.2.5](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.4...oxabl_nulls-v0.2.5) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.4 to 0.3.5
    * oxabl_scope bumped from 0.2.4 to 0.2.5
  * dev-dependencies
    * oxabl_parser bumped from 4.0.1 to 4.0.2

## [0.2.4](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.3...oxabl_nulls-v0.2.4) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.3 to 0.3.4
    * oxabl_schema bumped from 0.4.3 to 0.4.4
    * oxabl_scope bumped from 0.2.3 to 0.2.4
  * dev-dependencies
    * oxabl_parser bumped from 4.0.0 to 4.0.1
    * oxabl_schema bumped from 0.4.3 to 0.4.4

## [0.2.3](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.2...oxabl_nulls-v0.2.3) (2026-11-06)


### Performance Improvements

* **nulls:** reuse fact buffers in the dataflow solver ([7425896](https://github.com/oxabl-project/oxabl/commit/7425896f545d730499e0ad0cddc8c8f93e89dfa1))
* **pipeline:** build TX004's workspace summaries on all cores ([75d9f8e](https://github.com/oxabl-project/oxabl/commit/75d9f8e1bc29a50364db54900c7161e53680dcb6))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_flow bumped from 0.3.2 to 0.3.3
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_schema bumped from 0.4.2 to 0.4.3
    * oxabl_scope bumped from 0.2.2 to 0.2.3
  * dev-dependencies
    * oxabl_parser bumped from 3.0.2 to 4.0.0
    * oxabl_schema bumped from 0.4.2 to 0.4.3

## [0.2.2](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.1...oxabl_nulls-v0.2.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.1 to 0.3.2
    * oxabl_schema bumped from 0.4.1 to 0.4.2
    * oxabl_scope bumped from 0.2.1 to 0.2.2
  * dev-dependencies
    * oxabl_parser bumped from 3.0.1 to 3.0.2
    * oxabl_schema bumped from 0.4.1 to 0.4.2

## [0.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.2.0...oxabl_nulls-v0.2.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.0 to 0.3.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1
    * oxabl_scope bumped from 0.2.0 to 0.2.1
  * dev-dependencies
    * oxabl_parser bumped from 3.0.0 to 3.0.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.1.0...oxabl_nulls-v0.2.0) (2026-10-16)


### Features

* **nulls:** add oxabl_nulls, the records a failed FIND ... NO-ERROR may leave missing ([a6400ca](https://github.com/oxabl-project/oxabl/commit/a6400ca553a01d5adb1370702a6c7e1b44ea5283))
* **nulls:** NL004 nullable-db-field ([7515ae3](https://github.com/oxabl-project/oxabl/commit/7515ae326c0326fd984cc5b61e8a33e49d38e772))
* **nulls:** strict ABL M5: oxabl_nulls, NL001, NL002 and NL003 ([906d636](https://github.com/oxabl-project/oxabl/commit/906d636b6a35509bce15cb92cda5aefda72dd527))
* **nulls:** track local unknown values through unit control flow ([3d39621](https://github.com/oxabl-project/oxabl/commit/3d396219ab936312b1e4ca6743847f27a5f0312d))
* **nulls:** treat database fields the schema starts at ? as sources of unknown values ([3b39aba](https://github.com/oxabl-project/oxabl/commit/3b39abaecb3b1477f1a2e26444511e27ca7c6ced))


### Bug Fixes

* **nulls:** a counted loop with constant bounds that run its body exits after an iteration ([356d862](https://github.com/oxabl-project/oxabl/commit/356d862d475d017bb0a4c23536d73c6534d8b68a))
* **nulls:** a literal zero divisor is Unknown, not a source of ? ([f9e4bbf](https://github.com/oxabl-project/oxabl/commit/f9e4bbf36dbdf4807ba9b900a2fece1b98940085))
* **nulls:** forget locals that triggers or a REPEAT loop may write ([7d8a4c3](https://github.com/oxabl-project/oxabl/commit/7d8a4c34f7393b4061f8036a280d3a6f50db7bfa))
* **nulls:** frame fields, per-site dependent finds and unreadable ERROR-STATUS tests ([16b5ce2](https://github.com/oxabl-project/oxabl/commit/16b5ce2abb02fbe2d39ff828822e7949f0422f35))
* **nulls:** make the value transfers monotone and bound both solves ([2268fc1](https://github.com/oxabl-project/oxabl/commit/2268fc18490b07735d6a5004eedf0d5ff4ade8da))
* **nulls:** the OF list of an ON header names widgets, not record reads ([1966e24](https://github.com/oxabl-project/oxabl/commit/1966e242ec18d901da8793495a46bc4a344ab304))
* **scope:** mark a reference in an unknown statement form as opaque for temp-tables too ([d911d47](https://github.com/oxabl-project/oxabl/commit/d911d473d4d41007f4e292cdf597e44c49b1fe59))


### Performance Improvements

* **nulls:** bound the work of the null analyses ([edbd5cb](https://github.com/oxabl-project/oxabl/commit/edbd5cb128509b93fd3f51dee3a939430055b3b2))
* **nulls:** bound the work of the null analyses and report units that fall back ([5cebc88](https://github.com/oxabl-project/oxabl/commit/5cebc88ee58a024e00972a8990f1df7483dd53cc))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_flow bumped from 0.2.0 to 0.3.0
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
    * oxabl_scope bumped from 0.1.0 to 0.2.0
  * dev-dependencies
    * oxabl_parser bumped from 2.0.0 to 3.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
