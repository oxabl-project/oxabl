# Changelog

## [0.13.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.12.0...oxabl_codegen-v0.13.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **builtin:** built-in classes from a reflected catalog ([#872](https://github.com/oxabl-project/oxabl/issues/872)) ([3e4f393](https://github.com/oxabl-project/oxabl/commit/3e4f393a86942b21abb32f7214dac9b99161c9e8))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997)) ([a01e209](https://github.com/oxabl-project/oxabl/commit/a01e209baafbe64448ea85a0eeb08f6da97728f6))


### Performance Improvements

* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_semantic bumped from 11.0.0 to 12.0.0

## [0.12.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.11.0...oxabl_codegen-v0.12.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **schema:** oxabl check lints the configured .df files under its path and a .df file named on the command line, so a project with such a file can get new findings and a new exit code. The daemon contract goes from 8 to 9.
* **schema:** workspaces that list delta .df files see the folded schema, and SchemaLoader::load_file_alone is replaced by load_file_after.

### Features

* **schema:** .df files as a language, the .df rules and the schema tree from the daemon ([#908](https://github.com/oxabl-project/oxabl/issues/908)) ([40c7494](https://github.com/oxabl-project/oxabl/commit/40c7494f1e9c5b5cbe8070d343e96aac555ac2fd))
* **schema:** lossless .df tree, schema values and the first schema-aware code rules ([#906](https://github.com/oxabl-project/oxabl/issues/906)) ([0666138](https://github.com/oxabl-project/oxabl/commit/06661380f3dd6434ab72ea0e9ac46f923ac5fdfb))


### Bug Fixes

* **parser:** accept seven legal ABL forms that the parser rejected ([#925](https://github.com/oxabl-project/oxabl/issues/925)) ([0ecb64a](https://github.com/oxabl-project/oxabl/commit/0ecb64a67fec131c8afea9cdea0ca62eaa518b4c))

## [0.11.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.10.0...oxabl_codegen-v0.11.0) (2026-12-02)


### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))

## [0.10.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.9.0...oxabl_codegen-v0.10.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))

## [0.9.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.8.0...oxabl_codegen-v0.9.0) (2026-11-27)


### Features

* **lsp:** code completion for keywords, snippets and names in scope ([#534](https://github.com/oxabl-project/oxabl/issues/534)) ([e600394](https://github.com/oxabl-project/oxabl/commit/e6003942dd5ee81663503acc3ed0422689f80348))

## [0.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.7.1...oxabl_codegen-v0.8.0) (2026-11-24)


### Features

* **lsp:** hover with types, signatures, built-in docs and schema fields ([ca50283](https://github.com/oxabl-project/oxabl/commit/ca502838f6343f5f28a225df5e8b64020b304263))


### Bug Fixes

* **lint:** read date constants as DATE, accept converted INITIAL constants, and place LINT0004 findings ([1baf226](https://github.com/oxabl-project/oxabl/commit/1baf226acce5ae3a89372a1b45835e3f28b9776b))
* **vscode:** bound the nesting of comments and include references in the grammar ([66cb2f5](https://github.com/oxabl-project/oxabl/commit/66cb2f524d1f0f29e1084c25d00bbdb22b969751))


### Performance Improvements

* **vscode:** lead keyword rules with a word boundary, not a look-behind ([27de1bb](https://github.com/oxabl-project/oxabl/commit/27de1bbf184cf053cea2e358b64a577c62ca4f66))

## [0.7.1](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.7.0...oxabl_codegen-v0.7.1) (2026-11-11)


### Bug Fixes

* **vscode:** a table named like an unreserved keyword is a name ([7b18ad9](https://github.com/oxabl-project/oxabl/commit/7b18ad931c08e3261c615a590c27e61a93328609))

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.6.0...oxabl_codegen-v0.7.0) (2026-11-10)


### Features

* **codegen:** generate the VS Code grammar from a template and the keyword data ([be52d78](https://github.com/oxabl-project/oxabl/commit/be52d780276709eb9064c55c0b04d737653661f6))
* **vscode:** ABL syntax highlighting, extension releases and self-update ([8ee30f8](https://github.com/oxabl-project/oxabl/commit/8ee30f8be3d7075224c756447efbfd932059caf9))

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.5.1...oxabl_codegen-v0.6.0) (2026-10-16)


### Features

* **codegen:** merge the Progress.* built-in classes into the index ([2da1d7f](https://github.com/oxabl-project/oxabl/commit/2da1d7f3357db383019f84ddbc164743e2e75153)), closes [#154](https://github.com/oxabl-project/oxabl/issues/154)
* **codegen:** scrape the Progress built-in class index from the ABL API docs ([f7cbbdf](https://github.com/oxabl-project/oxabl/commit/f7cbbdf78e9fb16df886ff060b3e4666e6c82633)), closes [#154](https://github.com/oxabl-project/oxabl/issues/154)
* **semantic:** recognize documented OpenEdge built-in types ([a528bbc](https://github.com/oxabl-project/oxabl/commit/a528bbc0f7953dcc355a88c91e2a5438099f1d37)), closes [#154](https://github.com/oxabl-project/oxabl/issues/154)


### Bug Fixes

* **codegen:** decode only a trailing generic in built-in class page names ([307ac14](https://github.com/oxabl-project/oxabl/commit/307ac14fb2aa1b7b6293a7e7afd40150a2427af1)), closes [#154](https://github.com/oxabl-project/oxabl/issues/154)
* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **lexer:** register OVERLAY, OS-DIR, NEW and the byte-order constants as built-ins ([e6552d6](https://github.com/oxabl-project/oxabl/commit/e6552d646caf5666c746efbc7b68b5a2b4e34eec)), closes [#183](https://github.com/oxabl-project/oxabl/issues/183)
* **lexer:** register UPPER, LOWER, SET-SIZE, PUT-* and WIDGET-H* as built-in functions ([5250ddf](https://github.com/oxabl-project/oxabl/commit/5250ddf8acd7de9bd328ffac2a7f04063e425a15))
* **parser:** parse the SEEK statement and register USER as the USERID abbreviation ([73fb2f9](https://github.com/oxabl-project/oxabl/commit/73fb2f99979f98bcf25d7362b82f72683fd400e7))
* **semantic:** read ON ... OF targets and register missing built-ins ([a5899ba](https://github.com/oxabl-project/oxabl/commit/a5899ba049ea4d16c57feaf21f8f709996c8b050))


### Performance Improvements

* **lexer:** narrow keyword dispatch and scan ASCII runs ([78803ae](https://github.com/oxabl-project/oxabl/commit/78803ae6c77cf5229387674ad8f5f765e9c53295))

## [0.5.1](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.5.0...oxabl_codegen-v0.5.1) (2026-10-14)


### Bug Fixes

* **parser:** model DYNAMIC-NEW as a function call ([26b77f2](https://github.com/oxabl-project/oxabl/commit/26b77f25d442080c8c74246215526b72b487ce39))

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.4.0...oxabl_codegen-v0.5.0) (2026-08-04)


### Features

* **ast:** full-fidelity spans on AST wrapper nodes ([#91](https://github.com/oxabl-project/oxabl/issues/91)) ([2e774b1](https://github.com/oxabl-project/oxabl/commit/2e774b1338bd9c9ff0db014e2cdc238db10801a7))
* close residual LINT0001 language-coverage gaps ([#58](https://github.com/oxabl-project/oxabl/issues/58)) ([b3124fd](https://github.com/oxabl-project/oxabl/commit/b3124fdf3fe6c60472e94e5d6fa4f63b3e84d1a1))
* **formatter:** oxabl_formatter layout engine (Track B slice 3) ([#93](https://github.com/oxabl-project/oxabl/issues/93)) ([11a9659](https://github.com/oxabl-project/oxabl/commit/11a9659afd5e62912a34fba93b8945b92a033219))
* resolve abbreviated built-in function calls in undefined-symbol lint ([3f45edd](https://github.com/oxabl-project/oxabl/commit/3f45edd11e2f33f6c924a14d1d43c772ae8bcd47))
* resolve abbreviated built-in function calls in undefined-symbol lint ([7f763a3](https://github.com/oxabl-project/oxabl/commit/7f763a39c99d66e8f1e45d5e598ab9d18f197f66))


### Bug Fixes

* resolve built-in ABL functions in undefined-symbol lint ([c47b55a](https://github.com/oxabl-project/oxabl/commit/c47b55a694ec62297359d96b3bd36881965abc43)), closes [#58](https://github.com/oxabl-project/oxabl/issues/58)
* silence LINT0001 for MAX/MIN/ABS/VALUE, NO-APPLY, lock method args ([1e997d2](https://github.com/oxabl-project/oxabl/commit/1e997d201e9d42a0240ca9958523c9c98085e4f4))

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.3.0...oxabl_codegen-v0.4.0) (2026-04-13)


### Features

* **parser:** add preprocessor statement parsing ([a2f82fd](https://github.com/oxabl-project/oxabl/commit/a2f82fd7032dda5fc7c27c3dccead1cf652eec17))
* **parser:** add preprocessor statement parsing ([eea5606](https://github.com/oxabl-project/oxabl/commit/eea560646d49c24614f9bce123432523781defe1))
* **parser:** add stream and frame parsing ([e959ffd](https://github.com/oxabl-project/oxabl/commit/e959ffd74e5a2459800eb076a4e19547d3b3ae70))


### Bug Fixes

* **parser:** handle many real-world ABL patterns ([386fbce](https://github.com/oxabl-project/oxabl/commit/386fbce593b5972586760d3f3f5872d76bf69d9a))


### Performance Improvements

* **lexer:** eliminate heap allocations in keyword matching ([2fa1b87](https://github.com/oxabl-project/oxabl/commit/2fa1b87f9c7bb37ea3fa699a9e4073a34d8c5226))
* **lexer:** eliminate heap allocations in keyword matching ([c7553f7](https://github.com/oxabl-project/oxabl/commit/c7553f7d46f0867c43794e7afdd65eb31795953b))
* **lexer:** use length-dispatched match in match_keyword() ([3a24353](https://github.com/oxabl-project/oxabl/commit/3a243534295d9b3737f056fb107816449ba06c45))

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.2.0...oxabl_codegen-v0.3.0) (2026-04-03)


### Features

* **workspace:** Add publish job to release workflow and add required fields to crates ([e819219](https://github.com/oxabl-project/oxabl/commit/e81921955ff078af912aa3e590673ffe3ed576fa))
* **workspace:** Add publish job to release workflow and add required… ([439b2f5](https://github.com/oxabl-project/oxabl/commit/439b2f5397bc899948fd38227fe98f7b667c18db))

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.1.0...oxabl_codegen-v0.2.0) (2026-04-03)


### Features

* **codegen, lexer:** New callable function list ([b7fba6f](https://github.com/oxabl-project/oxabl/commit/b7fba6f04d922b02f24d28dc85637d5117a69698))
* **codegen:** Added codegen, resources, and overrides ([c02b4b3](https://github.com/oxabl-project/oxabl/commit/c02b4b3e678ef2a49bbf77632d7f3a54a3a70fa9))
* **codegen:** Massive code gen overhaul ([72a60b5](https://github.com/oxabl-project/oxabl/commit/72a60b52c58aa63cac07899e68155049fbefd5d6))
* **codegen:** Refactor ([4697aab](https://github.com/oxabl-project/oxabl/commit/4697aabd67a73abf0a04a009e6c42a74aaf47618))


### Bug Fixes

* **lexer:** Number Literals ([6c41218](https://github.com/oxabl-project/oxabl/commit/6c412185736f01add009436f8f303c7e0211fe12))
