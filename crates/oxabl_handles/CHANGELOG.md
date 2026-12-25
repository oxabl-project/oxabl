# Changelog

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.5.4...oxabl_handles-v0.6.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **lint:** find more true lock, handle and loop defects in the strict rules ([#961](https://github.com/oxabl-project/oxabl/issues/961)) ([42dd205](https://github.com/oxabl-project/oxabl/commit/42dd205726304c8d9e75b1b85fa68cec3ea0831b))
* **parser:** model OPEN QUERY, and publish without a third test run ([#992](https://github.com/oxabl-project/oxabl/issues/992)) ([5479bfe](https://github.com/oxabl-project/oxabl/commit/5479bfe907d6184652c33e241c0b0a88be111e59))


### Bug Fixes

* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_flow bumped from 0.7.4 to 0.8.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
  * dev-dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0

## [0.5.4](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.5.3...oxabl_handles-v0.5.4) (2026-12-19)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.3 to 0.7.4
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
  * dev-dependencies
    * oxabl_parser bumped from 8.0.3 to 9.0.0

## [0.5.3](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.5.2...oxabl_handles-v0.5.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.2 to 0.7.3
  * dev-dependencies
    * oxabl_parser bumped from 8.0.2 to 8.0.3

## [0.5.2](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.5.1...oxabl_handles-v0.5.2) (2026-12-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_flow bumped from 0.7.1 to 0.7.2
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
  * dev-dependencies
    * oxabl_parser bumped from 8.0.1 to 8.0.2

## [0.5.1](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.5.0...oxabl_handles-v0.5.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.7.0 to 0.7.1
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
  * dev-dependencies
    * oxabl_parser bumped from 8.0.0 to 8.0.1

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.4.0...oxabl_handles-v0.5.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** make Expression Copy and intern names in a hash table of ids ([#643](https://github.com/oxabl-project/oxabl/issues/643)) ([b89fe4b](https://github.com/oxabl-project/oxabl/commit/b89fe4b0b97dabfac0172448a8c2cc181d700f0e))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_parser bumped from 7.0.0 to 8.0.0

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.3.2...oxabl_handles-v0.4.0) (2026-11-27)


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
  * dev-dependencies
    * oxabl_parser bumped from 6.0.0 to 7.0.0

## [0.3.2](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.3.1...oxabl_handles-v0.3.2) (2026-11-27)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_flow bumped from 0.5.1 to 0.5.2
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
  * dev-dependencies
    * oxabl_parser bumped from 5.0.1 to 6.0.0

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.3.0...oxabl_handles-v0.3.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.5.0 to 0.5.1
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
  * dev-dependencies
    * oxabl_parser bumped from 5.0.0 to 5.0.1

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.10...oxabl_handles-v0.3.0) (2026-11-24)


### ⚠ BREAKING CHANGES

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB

### Features

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB ([8e14ef7](https://github.com/oxabl-project/oxabl/commit/8e14ef72ecfac9f8e8d32b62ad5f5aba847158eb))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_flow bumped from 0.4.1 to 0.5.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
  * dev-dependencies
    * oxabl_parser bumped from 4.1.1 to 5.0.0

## [0.2.10](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.9...oxabl_handles-v0.2.10) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.4.0 to 0.4.1
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
  * dev-dependencies
    * oxabl_parser bumped from 4.1.0 to 4.1.1

## [0.2.9](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.8...oxabl_handles-v0.2.9) (2026-11-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_flow bumped from 0.3.8 to 0.4.0
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
  * dev-dependencies
    * oxabl_parser bumped from 4.0.5 to 4.1.0

## [0.2.8](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.7...oxabl_handles-v0.2.8) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.7 to 0.3.8
  * dev-dependencies
    * oxabl_parser bumped from 4.0.4 to 4.0.5

## [0.2.7](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.6...oxabl_handles-v0.2.7) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.6 to 0.3.7
  * dev-dependencies
    * oxabl_parser bumped from 4.0.3 to 4.0.4

## [0.2.6](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.5...oxabl_handles-v0.2.6) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.5 to 0.3.6
  * dev-dependencies
    * oxabl_parser bumped from 4.0.2 to 4.0.3

## [0.2.5](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.4...oxabl_handles-v0.2.5) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.4 to 0.3.5
  * dev-dependencies
    * oxabl_parser bumped from 4.0.1 to 4.0.2

## [0.2.4](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.3...oxabl_handles-v0.2.4) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.3 to 0.3.4
  * dev-dependencies
    * oxabl_parser bumped from 4.0.0 to 4.0.1

## [0.2.3](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.2...oxabl_handles-v0.2.3) (2026-11-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_flow bumped from 0.3.2 to 0.3.3
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
  * dev-dependencies
    * oxabl_parser bumped from 3.0.2 to 4.0.0

## [0.2.2](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.1...oxabl_handles-v0.2.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.1 to 0.3.2
  * dev-dependencies
    * oxabl_parser bumped from 3.0.1 to 3.0.2

## [0.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.2.0...oxabl_handles-v0.2.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_flow bumped from 0.3.0 to 0.3.1
  * dev-dependencies
    * oxabl_parser bumped from 3.0.0 to 3.0.1

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.1.0...oxabl_handles-v0.2.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **parser:** StatementKind::Procedure has a new `is_external` field. Code that builds or destructures it without `..` must add the field.
* **handles:** `oxabl_semantic::AnalysisContext` has a new public field, `include_regions`. Code that builds it with a struct literal must set it;

### Features

* **handles:** add oxabl_handles, lifetimes of dynamic objects per unit ([005ae67](https://github.com/oxabl-project/oxabl/commit/005ae67771f889bd80c71d268554ae43b16b3b3d))
* **handles:** read compound guards, failed NO-ERROR creates and class widget pools ([881727e](https://github.com/oxabl-project/oxabl/commit/881727ee87815748f33a87281d9d1ed56c9f4fac))
* **handles:** read the new create, delete, pool, release and apply forms ([a6b51d2](https://github.com/oxabl-project/oxabl/commit/a6b51d22b9c464baa0e3088a84e2ad5c623730ee))
* **parser:** mark EXTERNAL procedure declarations ([aee65aa](https://github.com/oxabl-project/oxabl/commit/aee65aa962334a06fb829d839a254ee6ba35c1d0))
* **scope:** strict-analysis M3: oxabl_scope, the LISTING harness, LK001-LK003 and TX001-TX005 ([d4779c9](https://github.com/oxabl-project/oxabl/commit/d4779c9f0ff420c55403a67b93c773dd24a4c6dd))


### Bug Fixes

* **handles:** close false-positive causes found in the HD001-HD005 triage ([d4e211c](https://github.com/oxabl-project/oxabl/commit/d4e211ce75927af28a0370fbd4966e73970b78ad))
* **handles:** do not bind a call to a body whose parameter cannot take the argument ([e58e019](https://github.com/oxabl-project/oxabl/commit/e58e01916ecf0109884b25403d78c83374db01bc))
* **handles:** model calls, :HANDLE identity, unmapped frees, COPY-LOB, shadowed frees and a work budget ([05f23ef](https://github.com/oxabl-project/oxabl/commit/05f23ef729196a3175317ac9d3b89815c3042c03))
* **handles:** read only the callee bodies that run, and bound the read ([613fad3](https://github.com/oxabl-project/oxabl/commit/613fad34c004b5b5853a7d42470f6790a0026d1d))
* **handles:** read what a callee does with a handle, resolve methods by receiver ([9227fe2](https://github.com/oxabl-project/oxabl/commit/9227fe2c7ea3907a02116b1e8c4b8fe6004fa3d5))
* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))


### Performance Improvements

* **handles:** find a create's unit in the shared CFGs ([c1e5e0a](https://github.com/oxabl-project/oxabl/commit/c1e5e0a5decf8056308a6e58acda786db65982b9))
* **handles:** keep statement facts only for units that create something ([5634d47](https://github.com/oxabl-project/oxabl/commit/5634d47e5eed16f1d442eec5e3204a380237603c))
* **lint:** build the CFGs once for the scope and handle analyses ([b72e92a](https://github.com/oxabl-project/oxabl/commit/b72e92a3a3bab5b0f7fea6a9a1fcf2eeba79a1c7))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_flow bumped from 0.2.0 to 0.3.0
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
  * dev-dependencies
    * oxabl_parser bumped from 2.0.0 to 3.0.0
