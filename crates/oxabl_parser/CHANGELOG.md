# Changelog

## [10.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v9.0.0...oxabl_parser-v10.0.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996))
* **lint:** code that builds `StatementKind::Class` or `StatementKind::Interface`, or matches them without `..`, must name the new fields.
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* **lint:** report ABL that compiles and then gives a wrong result, hangs or fails ([#994](https://github.com/oxabl-project/oxabl/issues/994)) ([451399b](https://github.com/oxabl-project/oxabl/commit/451399ba954efa9eb256d987e24c8b5668473b21))
* **lint:** report unsafe database writes and broken class contracts ([#971](https://github.com/oxabl-project/oxabl/issues/971)) ([09121a3](https://github.com/oxabl-project/oxabl/commit/09121a352e32ee53519985529f59b921a7b06c8b))
* **parser:** model OPEN QUERY, and publish without a third test run ([#992](https://github.com/oxabl-project/oxabl/issues/992)) ([5479bfe](https://github.com/oxabl-project/oxabl/commit/5479bfe907d6184652c33e241c0b0a88be111e59))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002)) ([b665be3](https://github.com/oxabl-project/oxabl/commit/b665be318b66f0760fc6abc9a27a5558db3bbcf8))
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988)) ([2787899](https://github.com/oxabl-project/oxabl/commit/278789937c7b20ed893b118526b6d8ae36a690de))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997)) ([a01e209](https://github.com/oxabl-project/oxabl/commit/a01e209baafbe64448ea85a0eeb08f6da97728f6))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987)) ([853adcf](https://github.com/oxabl-project/oxabl/commit/853adcf1a473e244e4c3c980239d8ea62a8e15e7))


### Bug Fixes

* judge class names in headers and operands, and members of WinForms controls ([#963](https://github.com/oxabl-project/oxabl/issues/963)) ([216dd87](https://github.com/oxabl-project/oxabl/commit/216dd878b10a7c2ab4072166e56858543f046a9d))
* **parser:** accept more forms, end a token slice, refuse a misplaced colon ([#950](https://github.com/oxabl-project/oxabl/issues/950)) ([c841bd4](https://github.com/oxabl-project/oxabl/commit/c841bd466f09aa5aa00597b5c1cf39b30475cef0))
* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))
* read nested references, unseen qualifiers and the fields that forms name ([#964](https://github.com/oxabl-project/oxabl/issues/964)) ([b4049e0](https://github.com/oxabl-project/oxabl/commit/b4049e06f5b718dade836bd3814bc8c63c3ca06a))
* **schema:** find every statement that names a table, and read db.table as a record ([#960](https://github.com/oxabl-project/oxabl/issues/960)) ([be1ef9e](https://github.com/oxabl-project/oxabl/commit/be1ef9e3a117288ccfff33769729e49914efc329))


### Performance Improvements

* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.12.4 to 0.13.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v8.0.3...oxabl_parser-v9.0.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **schema:** workspaces that list delta .df files see the folded schema, and SchemaLoader::load_file_alone is replaced by load_file_after.

### Features

* **schema:** lossless .df tree, schema values and the first schema-aware code rules ([#906](https://github.com/oxabl-project/oxabl/issues/906)) ([0666138](https://github.com/oxabl-project/oxabl/commit/06661380f3dd6434ab72ea0e9ac46f923ac5fdfb))


### Bug Fixes

* **parser:** accept seven legal ABL forms that the parser rejected ([#925](https://github.com/oxabl-project/oxabl/issues/925)) ([0ecb64a](https://github.com/oxabl-project/oxabl/commit/0ecb64a67fec131c8afea9cdea0ca62eaa518b4c))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.12.3 to 0.12.4
    * oxabl_workspace bumped from 6.1.0 to 7.0.0

## [8.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v8.0.2...oxabl_parser-v8.0.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.12.2 to 0.12.3
    * oxabl_workspace bumped from 6.0.1 to 6.1.0

## [8.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v8.0.1...oxabl_parser-v8.0.2) (2026-12-06)


### Bug Fixes

* release blockers in format, lint, completion, references and the subtype index ([#882](https://github.com/oxabl-project/oxabl/issues/882)) ([1198e8d](https://github.com/oxabl-project/oxabl/commit/1198e8d799d13a38503c2d6d4108b55e160b00ce))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.12.1 to 0.12.2
    * oxabl_workspace bumped from 6.0.0 to 6.0.1

## [8.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v8.0.0...oxabl_parser-v8.0.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.12.0 to 0.12.1
    * oxabl_workspace bumped from 5.0.0 to 6.0.0

## [8.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v7.0.0...oxabl_parser-v8.0.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Bug Fixes

* **parser:** accept NO-PREFETCH in FIND ([#658](https://github.com/oxabl-project/oxabl/issues/658)) ([d1eb5ba](https://github.com/oxabl-project/oxabl/commit/d1eb5baf2cff8adf53752a19280a489f46d2f049))
* **parser:** give the name of an ACCUMULATE its own span ([#722](https://github.com/oxabl-project/oxabl/issues/722)) ([92a102a](https://github.com/oxabl-project/oxabl/commit/92a102adb6d072da45e6d8d065071e61d879fb30))
* **parser:** read the access mode, STATIC and serialization of VAR ([#659](https://github.com/oxabl-project/oxabl/issues/659)) ([7dedb69](https://github.com/oxabl-project/oxabl/commit/7dedb698f87a6d78b8f05379ef3b293ae56ab615))
* **parser:** read the record phrase options as the compiler does ([#675](https://github.com/oxabl-project/oxabl/issues/675)) ([6687ea3](https://github.com/oxabl-project/oxabl/commit/6687ea3d2501cade4e27be793cf9490447acf765))
* **parser:** refuse VAR LIKE and keep the parameters of PUBLISH ... FROM ([#676](https://github.com/oxabl-project/oxabl/issues/676)) ([8cea2ef](https://github.com/oxabl-project/oxabl/commit/8cea2ef736eb1a556a833ed7c3d78339bd637a67))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** make Expression Copy and intern names in a hash table of ids ([#643](https://github.com/oxabl-project/oxabl/issues/643)) ([b89fe4b](https://github.com/oxabl-project/oxabl/commit/b89fe4b0b97dabfac0172448a8c2cc181d700f0e))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* fix fresh completion diff, finish [#630](https://github.com/oxabl-project/oxabl/issues/630) parser presizing, cache daemon pass config, and pre-fill NodeIndexVec ([#636](https://github.com/oxabl-project/oxabl/issues/636)) ([1d55278](https://github.com/oxabl-project/oxabl/commit/1d5527853d07ce13440452a3247dd453e71f1f27))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.11.0 to 0.12.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0

## [7.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v6.0.0...oxabl_parser-v7.0.0) (2026-11-27)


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
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.10.0 to 0.11.0
    * oxabl_workspace bumped from 3.8.0 to 4.0.0

## [6.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v5.0.1...oxabl_parser-v6.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **lexer:** `TokenValue::String` is now only the normalized spelling of an escaped identifier. A string literal, a date constant and an include reference have `TokenValue::Text { start, end }`; read the text with `Token::text(source)`.
* **parser:** a CREATE whose tail does not parse leaves a parse error

### Features

* **lsp:** code completion for keywords, snippets and names in scope ([#534](https://github.com/oxabl-project/oxabl/issues/534)) ([e600394](https://github.com/oxabl-project/oxabl/commit/e6003942dd5ee81663503acc3ed0422689f80348))
* **semantic:** type member access and method calls on user classes ([fdf97e3](https://github.com/oxabl-project/oxabl/commit/fdf97e3a89b59c6d3481bd227ecf43557e290f81))


### Bug Fixes

* **lsp:** an edit no longer waits for a running diagnostics analysis ([#609](https://github.com/oxabl-project/oxabl/issues/609)) ([5a5e83f](https://github.com/oxabl-project/oxabl/commit/5a5e83f26c7f9051de5a62b1e69956fcbad39b24))
* **parser:** a CREATE whose tail does not parse leaves a parse error ([068cfa8](https://github.com/oxabl-project/oxabl/commit/068cfa830a0d911686cca9069d83e85bc678288f))
* **parser:** a USING read in a rewound CREATE does not reach an earlier statement ([27405e4](https://github.com/oxabl-project/oxabl/commit/27405e4ec81b3ac732de7ea30732014782effc72))


### Performance Improvements

* **bench:** end-to-end and memory benchmarks, and a generated ERP-sized workspace ([#569](https://github.com/oxabl-project/oxabl/issues/569)) ([e819edc](https://github.com/oxabl-project/oxabl/commit/e819edcfd261e43755178e6e20c44cc650b757e4))
* **check:** index each file once for the run, and design one unit for each text ([#591](https://github.com/oxabl-project/oxabl/issues/591)) ([e0793f4](https://github.com/oxabl-project/oxabl/commit/e0793f470b87704020328d26fe4b495ab27d9cdb))
* **index:** read the tokens, not a parse, to tell if a file may be expanded ([#581](https://github.com/oxabl-project/oxabl/issues/581)) ([fdc4a50](https://github.com/oxabl-project/oxabl/commit/fdc4a507c6c661e0c060b6ff9222c3cc02217359))
* **lexer:** keep the text of a literal as its place in the source ([#593](https://github.com/oxabl-project/oxabl/issues/593)) ([0f6ac35](https://github.com/oxabl-project/oxabl/commit/0f6ac35554c111b45456974eeb2e2152f4a97f46))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.9.1 to 0.10.0
    * oxabl_workspace bumped from 3.7.1 to 3.8.0

## [5.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v5.0.0...oxabl_parser-v5.0.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.9.0 to 0.9.1
    * oxabl_workspace bumped from 3.7.0 to 3.7.1

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v4.1.1...oxabl_parser-v5.0.0) (2026-11-24)


### ⚠ BREAKING CHANGES

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB
* **semantic:** stop SEM0001 false duplicates

### Features

* **lsp:** find references and the call hierarchy ([4fbab73](https://github.com/oxabl-project/oxabl/commit/4fbab733b91d8594a30071b5515bdd5b1cf73703))
* **lsp:** show a routine's database effects on hover ([772b5c6](https://github.com/oxabl-project/oxabl/commit/772b5c6943c456e18f080cb1ab7bc6dc89550e62))
* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB ([8e14ef7](https://github.com/oxabl-project/oxabl/commit/8e14ef72ecfac9f8e8d32b62ad5f5aba847158eb))


### Bug Fixes

* **lint:** read date constants as DATE, accept converted INITIAL constants, and place LINT0004 findings ([1baf226](https://github.com/oxabl-project/oxabl/commit/1baf226acce5ae3a89372a1b45835e3f28b9776b))
* **parser:** a failed CREATE trigger block is parsed once and keeps its names ([900bd57](https://github.com/oxabl-project/oxabl/commit/900bd57e4b5fb98e18f860772cf944cd2706bc5b))
* **semantic:** block definitions bind to the routine; record names need no schema ([c45acc6](https://github.com/oxabl-project/oxabl/commit/c45acc640dacda664d39c79cd2bf63d9eeee44d7))
* **semantic:** stop SEM0001 false duplicates ([619d300](https://github.com/oxabl-project/oxabl/commit/619d300863efacc54cdc85b36a4d853ec032beaf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.8.3 to 0.9.0
    * oxabl_workspace bumped from 3.6.2 to 3.7.0

## [4.1.1](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v4.1.0...oxabl_parser-v4.1.1) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.8.2 to 0.8.3
    * oxabl_workspace bumped from 3.6.1 to 3.6.2

## [4.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v4.0.5...oxabl_parser-v4.1.0) (2026-11-20)


### Features

* ABL document outline, and no-setup defaults for the editor ([375b8c4](https://github.com/oxabl-project/oxabl/commit/375b8c4704d4de20e8104c188fb0b9b7d6f2f855))


### Bug Fixes

* **parser:** a comment after a stray tilde and blanks keeps its kind ([080a4e8](https://github.com/oxabl-project/oxabl/commit/080a4e800d8843d1545e7470f583e6d3116bab3c))
* **parser:** an ENUM block may end with a bare END ([aea1993](https://github.com/oxabl-project/oxabl/commit/aea1993038fbb34355b0a96d39d40f9a883de588))
* **parser:** stop at a nesting and chain limit, and parse on a stack of known size ([7b741da](https://github.com/oxabl-project/oxabl/commit/7b741dae5637ba90408c8ac0a857464a5c44ee13))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.8.1 to 0.8.2
    * oxabl_workspace bumped from 3.6.0 to 3.6.1

## [4.0.5](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v4.0.4...oxabl_parser-v4.0.5) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.8.0 to 0.8.1
    * oxabl_workspace bumped from 3.5.0 to 3.6.0

## [4.0.4](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v4.0.3...oxabl_parser-v4.0.4) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.7.6 to 0.8.0

## [4.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v4.0.2...oxabl_parser-v4.0.3) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.7.5 to 0.7.6
    * oxabl_workspace bumped from 3.4.0 to 3.5.0

## [4.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v4.0.1...oxabl_parser-v4.0.2) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.7.4 to 0.7.5

## [4.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v4.0.0...oxabl_parser-v4.0.1) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.7.3 to 0.7.4
    * oxabl_workspace bumped from 3.3.0 to 3.4.0

## [4.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v3.0.2...oxabl_parser-v4.0.0) (2026-11-06)


### ⚠ BREAKING CHANGES

* **index:** inherited data members are in scope in a subclass

### Bug Fixes

* **index:** inherited data members are in scope in a subclass ([fde4113](https://github.com/oxabl-project/oxabl/commit/fde41134d4d4cfd7f2d6a8e70f00bbe759146d70))
* **parser:** accept Add as a method or procedure name ([ae97a29](https://github.com/oxabl-project/oxabl/commit/ae97a29b8ce5654a01d5a8c9e9d715e8b9914ebe))
* **parser:** accept an empty WHEN branch directly before END ([1de8ccb](https://github.com/oxabl-project/oxabl/commit/1de8ccb769938651acc41d20b6a7aa72c1ba7be3)), closes [#284](https://github.com/oxabl-project/oxabl/issues/284)
* **parser:** accept call modes, empty THEN, stray comma and CAN-FIND option order ([1f0a9e3](https://github.com/oxabl-project/oxabl/commit/1f0a9e32dba796de4c1ade6bc1a16af27e1d9389))
* **parser:** accept call modes, empty THEN, stray comma and CAN-FIND option order ([4855bae](https://github.com/oxabl-project/oxabl/commit/4855bae931ea93230e84d860a916764267952360))
* **parser:** accept keyword and digit-first names, USE-INDEX before WHERE, and CALL ([17337bc](https://github.com/oxabl-project/oxabl/commit/17337bc20af85a48629a251ff9ef1ea82b583825))
* **parser:** accept keyword names, digit-first names, USE-INDEX before WHERE and CALL ([e98605d](https://github.com/oxabl-project/oxabl/commit/e98605d223a7ec0893ea1e8ccb0235e57fcb6782))
* **parser:** accept WHILE before the counting loop, and {&name } ([f593e2d](https://github.com/oxabl-project/oxabl/commit/f593e2db26f11b35dc908188246fecc5f29d8e41))
* **parser:** accept WHILE before the counting loop, and {&name } ([d7b7e82](https://github.com/oxabl-project/oxabl/commit/d7b7e82ebc129d1e4129ef0b18d90a64fedce21f)), closes [#260](https://github.com/oxabl-project/oxabl/issues/260)
* **parser:** read short data type spellings as data types ([2510e7f](https://github.com/oxabl-project/oxabl/commit/2510e7f2221d8747ee6cd816c76322aa65f466df))
* **parser:** read short data type spellings as data types ([84bd0d3](https://github.com/oxabl-project/oxabl/commit/84bd0d3c8a8b0c8f5d6d48a006ce92948dcd90e0)), closes [#283](https://github.com/oxabl-project/oxabl/issues/283)
* **parser:** treat an empty OTHERWISE like an empty WHEN before END ([53fa759](https://github.com/oxabl-project/oxabl/commit/53fa759e248a44bfbc4c1291a4265acbcbb4f171))


### Performance Improvements

* **parser:** bench the newly accepted forms on their own fixture ([e6327b8](https://github.com/oxabl-project/oxabl/commit/e6327b8163c491c445848567f1b8965c04951cfe))
* **parser:** check short type spellings only where a class name would be ([9bfd016](https://github.com/oxabl-project/oxabl/commit/9bfd0161c87c53c89aa5dae3f65aefbc8ed0c522))
* **parser:** skip the stray comma in the statement loops ([827d3f7](https://github.com/oxabl-project/oxabl/commit/827d3f7e83a3f434d56d2c1e4fe66d7cf53a3c01))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.7.2 to 0.7.3
    * oxabl_workspace bumped from 3.2.0 to 3.3.0

## [3.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v3.0.1...oxabl_parser-v3.0.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.7.1 to 0.7.2
    * oxabl_workspace bumped from 3.1.0 to 3.2.0

## [3.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v3.0.0...oxabl_parser-v3.0.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.7.0 to 0.7.1
    * oxabl_workspace bumped from 3.0.0 to 3.1.0

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v2.0.0...oxabl_parser-v3.0.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **parser:** oxabl_lexer::Kind adds Bgcolor, Column, Fgcolor, NoTabStop, Row, SizeChars and SizePixels.
* **lexer:** oxabl_lexer::Kind adds the Printer variant.
* **parser:** `StreamOperation::From` and `StreamOperation::To` now carry a `StreamTarget` instead of an `Expression`; the new `StreamTarget::FileName` holds the bare file name.
* **parser:** StatementKind::Message gains a fields field.
* **parser:** StatementKind::Update and StatementKind::Set gain a fields field.
* **parser:** StatementKind::Update and StatementKind::Set have a new `options` field.
* **parser:** oxabl_lexer::Kind adds the Stop variant. Exhaustive matches must handle it.
* **parser:** StatementKind::Form and StatementKind::DefineFrame have a new `fields: Vec<FrameField>` field.
* **parser:** StatementKind has a new WaitFor variant; WAIT-FOR no longer parses to Skipped.
* **parser:** StatementKind has a new Apply variant; APPLY no longer parses to Skipped.
* **parser:** StatementKind has new Enable, Disable, Hide and View variants; those statements no longer parse to Skipped.
* **parser:** StatementKind has new Update and Set variants; UPDATE and SET no longer parse to Skipped.
* **parser:** StatementKind has new Form and DefineWidget variants and SymbolKind has a new Widget variant; FORM and static widget definitions no longer parse to Skipped.
* **parser:** StatementKind has new Pause, Down and Up variants; PAUSE, DOWN and UP no longer parse to Skipped.
* **parser:** StatementKind has new Export and Import variants; EXPORT and IMPORT no longer parse to Skipped.
* **lexer:** `oxabl_lexer::Kind` gains File, Total, Count, Average, Maximum, Minimum, SubTotal, SubCount, SubAverage, SubMaximum and SubMinimum; these words no longer lex as `Kind::Identifier`.
* **parser:** the exhaustive enum oxabl_lexer::Kind has new variants on this branch: Kind::RawTransfer here, and Kind::PackageProtected, Kind::Ordinal, Kind::Cdecl, Kind::Pascal and Kind::Stdcall from the PACKAGE-PROTECTED and EXTERNAL procedure option fixes.
* **parser:** StatementKind has a new Put variant; PUT no longer parses to Skipped.
* **parser:** Statement has a new public field, skipped_tail.
* **parser:** AccessModifier gains a PackageProtected variant.
* **parser:** StatementKind::Procedure has a new `is_external` field. Code that builds or destructures it without `..` must add the field.
* **lexer:** `OnAction::PersistentRun` gains `in_handle`.
* **parser:** `StatementKind::Class` has a new field, `use_widget_pool`. Code that builds the variant or matches it without `..` must name it.
* **parser:** new `StatementKind::ReleaseObject` and
* **parser:** `StatementKind::Do`, `Repeat` and `ForEach` have a new
* **parser:** StatementKind has a new VariableDeclarationList variant, so exhaustive matches on StatementKind must handle it.
* **lint:** StatementKind::Procedure gains an is_prototype field.

### Features

* **lexer:** add the PRINTER keyword for OUTPUT TO PRINTER ([02425b3](https://github.com/oxabl-project/oxabl/commit/02425b3ed2446746afaca9c868c03ca84effea68))
* **lexer:** lex FILE and the aggregate words as keywords ([8d3cde1](https://github.com/oxabl-project/oxabl/commit/8d3cde15d110bcc094910cdbc93c9e6e03e6e338))
* **lexer:** lex OBJECT, WIDGET and BUFFER-NAME as keywords ([cb99b14](https://github.com/oxabl-project/oxabl/commit/cb99b14ba33e78f13b12b00606b66f3726118e2d))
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


### Bug Fixes

* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **lint:** skip CATCH variables and EXTERNAL/IN procedure parameters in unused-variable ([0ac00a2](https://github.com/oxabl-project/oxabl/commit/0ac00a2b5f2ec41d27011a300430569310a68a5f)), closes [#195](https://github.com/oxabl-project/oxabl/issues/195) [#196](https://github.com/oxabl-project/oxabl/issues/196)
* **parser,index:** read every RUN target path shape whole ([079e451](https://github.com/oxabl-project/oxabl/commit/079e451c22e1ee7d604f71452314dbcc45eef44e)), closes [#227](https://github.com/oxabl-project/oxabl/issues/227)
* **parser:** accept any word written against a colon as a member name ([33dad7c](https://github.com/oxabl-project/oxabl/commit/33dad7cb079ded432cfd46448912565cce550c79))
* **parser:** accept EXTERNAL procedure options in any order ([41a4e99](https://github.com/oxabl-project/oxabl/commit/41a4e9941829e19f88e3374101dc1cb0af64690f))
* **parser:** accept GET-CODEPAGE(s), :NULL member and SERIALIZABLE class option ([90592e0](https://github.com/oxabl-project/oxabl/commit/90592e0189746319831386e1ec3716ffee7ecea0)), closes [#198](https://github.com/oxabl-project/oxabl/issues/198) [#192](https://github.com/oxabl-project/oxabl/issues/192) [#191](https://github.com/oxabl-project/oxabl/issues/191)
* **parser:** accept OVERRIDE in DEFINE PROPERTY ([91ca632](https://github.com/oxabl-project/oxabl/commit/91ca6324fcdb2d6ade0f63666fdaed82bbaf67cd))
* **parser:** accept OVERRIDE on either side of ABSTRACT in DEFINE PROPERTY ([ed32530](https://github.com/oxabl-project/oxabl/commit/ed32530cb96c71e16b0cf7602c015a8b9f3ec335))
* **parser:** accept TRANSACTION after the ON phrases of a DO block ([4af5116](https://github.com/oxabl-project/oxabl/commit/4af5116cfabd31925534db943e4414fd3a35ce1c))
* **parser:** accept unreserved type keywords as class names ([f8f1b44](https://github.com/oxabl-project/oxabl/commit/f8f1b442cc483f3ed3da37bf944dc2d05ba21814))
* **parser:** drop a dynamic buffer field from the unmodelled harvest ([e780737](https://github.com/oxabl-project/oxabl/commit/e780737730eac9f2804b76180d890f3689fd1bb9)), closes [#223](https://github.com/oxabl-project/oxabl/issues/223)
* **parser:** end a block header at a keyword against its colon ([000e6c2](https://github.com/oxabl-project/oxabl/commit/000e6c26ecaa9ceaf68e28f5fdd0c723a29438ed))
* **parser:** give RAW-TRANSFER, UNDERLINE and CURRENT-CHANGED their table edge ([d9e83df](https://github.com/oxabl-project/oxabl/commit/d9e83df85b4930f54e3afbeeb15c3099e81fc7b9))
* **parser:** handle STOP, comments between statement keywords, and bare metaschema fields ([a2b093b](https://github.com/oxabl-project/oxabl/commit/a2b093b74998b49260470fac9a4a25d23d3aef39))
* **parser:** keep parsing frame items after layout options ([ed6761d](https://github.com/oxabl-project/oxabl/commit/ed6761d1e56493ebe696fed4c83030c0ce58af92))
* **parser:** keep parsing frame items after VIEW-AS, SIZE, AT and colour options ([8839b62](https://github.com/oxabl-project/oxabl/commit/8839b623fe5f2e312ac6850e371b07cb88b51257))
* **parser:** keep the body of DO FOR and REPEAT FOR blocks ([57fc6d5](https://github.com/oxabl-project/oxabl/commit/57fc6d5d2371abfad6ea7c4562c3d055a4e053cf))
* **parser:** keep the database qualifier of a buffer or LIKE table ([2302914](https://github.com/oxabl-project/oxabl/commit/23029149faaa223c062e3ed411fb4bf084ff5d29))
* **parser:** keep the expression of a block header ON phrase action ([c930ea0](https://github.com/oxabl-project/oxabl/commit/c930ea016dcb12e644b3df2a34ed3baf7154f6f0)), closes [#226](https://github.com/oxabl-project/oxabl/issues/226)
* **parser:** keep the expressions of UPDATE, SET, FORM and ENABLE format options ([d3436fb](https://github.com/oxabl-project/oxabl/commit/d3436fb0428577d7c363068017323fd60582791c))
* **parser:** keep the table a signature buffer parameter names ([0843777](https://github.com/oxabl-project/oxabl/commit/0843777db35aa2595dd20d5faeaef40448425c8a)), closes [#139](https://github.com/oxabl-project/oxabl/issues/139)
* **parser:** merge class header option loop ([6d432a5](https://github.com/oxabl-project/oxabl/commit/6d432a5bcd97f1fed2ee5a6d40187b328449f520)), closes [#191](https://github.com/oxabl-project/oxabl/issues/191)
* **parser:** model DEFINE WORKFILE/WORK-TABLE and the ACCUM aggregate phrase ([ad51cbc](https://github.com/oxabl-project/oxabl/commit/ad51cbc97efa8f68a6b6e0103f37e3a8977ffe7b)), closes [#159](https://github.com/oxabl-project/oxabl/issues/159) [#184](https://github.com/oxabl-project/oxabl/issues/184)
* **parser:** parse NEW(buffer) and every byte-order constant as an expression ([d23e55f](https://github.com/oxabl-project/oxabl/commit/d23e55f39a72975da0a58fdf05168ed86a33cd12)), closes [#183](https://github.com/oxabl-project/oxabl/issues/183)
* **parser:** parse the CHOOSE statement as a skipped statement ([91bdc0b](https://github.com/oxabl-project/oxabl/commit/91bdc0b0d7f840597b5a1e56ba3c3488f4622524))
* **parser:** parse the PACKAGE-PROTECTED access modifier ([95d7b23](https://github.com/oxabl-project/oxabl/commit/95d7b23d30f45c079e1801b5e178100fd13a5e02))
* **parser:** parse the SEEK statement and register USER as the USERID abbreviation ([73fb2f9](https://github.com/oxabl-project/oxabl/commit/73fb2f99979f98bcf25d7362b82f72683fd400e7))
* **parser:** read a receiverless call to a keyword-named method as a call ([c0c70b4](https://github.com/oxabl-project/oxabl/commit/c0c70b41d2a8035e8e59c68641a581b3360f6aa2))
* **parser:** read an unquoted OUTPUT/INPUT file name as a name ([130d384](https://github.com/oxabl-project/oxabl/commit/130d384c83d7e61c4840cecb2f155b5d0c70b680))
* **parser:** read database-qualified names in record statements ([6d8cbf1](https://github.com/oxabl-project/oxabl/commit/6d8cbf10c5e64de5963dde999b0727d24b41e697))
* **parser:** read database-qualified tables in buffer and temp-table definitions ([161028f](https://github.com/oxabl-project/oxabl/commit/161028f56ca62f531c7be020b2d6e9bc528f7cb5))
* **parser:** read past the end of the tokens as the EOF token ([4123f7d](https://github.com/oxabl-project/oxabl/commit/4123f7db57ce689cfa52c41cfec3acabbf79a8b1))
* **parser:** report a missing class name after NEW instead of panicking ([4feba22](https://github.com/oxabl-project/oxabl/commit/4feba2270d3ccd6216536d2c12ad04ef0ee63508))
* **parser:** stop a block header's ON phrase at the end of the file ([f1a7ac0](https://github.com/oxabl-project/oxabl/commit/f1a7ac030398a80308e3cd182b068bcd1fc4dfc4))
* **parser:** take WHILE, TRANSACTION and ON phrases of a DO in any order ([1e807b2](https://github.com/oxabl-project/oxabl/commit/1e807b209f74a0d0ab4380834d80fa48eb1a38e2))
* **parser:** unquoted stream file names and MESSAGE UPDATE fields ([06c823c](https://github.com/oxabl-project/oxabl/commit/06c823cc47c388bbbcf63639cb32a3e8889e9a45))
* **semantic:** do not report a `..` RUN target as absent ([5c3074f](https://github.com/oxabl-project/oxabl/commit/5c3074f68c83213c99bc9c01e17d69e96d32687e)), closes [#227](https://github.com/oxabl-project/oxabl/issues/227)
* sweep of 25 open parser, semantic, lint and schema issues ([f01fcce](https://github.com/oxabl-project/oxabl/commit/f01fcce408f13c4c20050f712a683435b57a4a46))
* UPDATE/SET frame fields, shared summaries in check --watch, rustdoc links ([bd0df69](https://github.com/oxabl-project/oxabl/commit/bd0df6971eb692a65dcbc18ac89c160319952a01))


### Performance Improvements

* **parser:** always inline the token cursor reads ([0e99def](https://github.com/oxabl-project/oxabl/commit/0e99def149861b9fd9c9d09530c128b9e17be8e9))
* **parser:** parse a single-name VAR without a declaration list ([c2d0166](https://github.com/oxabl-project/oxabl/commit/c2d0166043749f33332780e33f5d25a7aea844f1))
* **parser:** presize the top-level statement list ([49857f2](https://github.com/oxabl-project/oxabl/commit/49857f253310cfabbfd09e583ef19b352e3cc8ae))
* win back parser, resolve and preprocessor time ([07a6324](https://github.com/oxabl-project/oxabl/commit/07a63246bca88025c833fba6c96e3d003465a819))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.6.0 to 0.7.0
    * oxabl_workspace bumped from 2.0.0 to 3.0.0

## [2.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v1.0.4...oxabl_parser-v2.0.0) (2026-10-14)


### ⚠ BREAKING CHANGES

* **parser:** DataType has a new variant, Generic, and ExpressionKind::New has a new field, type_arguments. Code that matches DataType exhaustively, or builds or matches New without `..`, must handle them.
* **parser:** StatementKind::Function has a new field, prototype_parameters. Code that builds the variant or matches it without `..` must name it.
* **parser:** oxabl_ast::CreateTargetKind has a new Call variant.
* **parser:** `StatementKind` gains an `Annotation` variant, so exhaustive matches over it need a new arm.

### Features

* **parser:** keep the parameters of a function prototype ([038c3ff](https://github.com/oxabl-project/oxabl/commit/038c3ff21b19654b47dcb17f5e153d3a42a58e80))
* **parser:** keep the type arguments of a generic class name ([6f5e3cb](https://github.com/oxabl-project/oxabl/commit/6f5e3cb11f3e20f4fa2c89e191c6e18c247b4ab9))
* **parser:** parse ABL annotations as a statement ([0de3bb6](https://github.com/oxabl-project/oxabl/commit/0de3bb6408e74e1bdbc729288713880d2d23bc90))


### Bug Fixes

* **parser:** accept DEFINE WORK-TABLE ([05f8df1](https://github.com/oxabl-project/oxabl/commit/05f8df1751b015538ecfbb907bb3020a3d7fd1a2))
* **parser:** end a skipped statement at a period followed by whitespace ([bf6b5ff](https://github.com/oxabl-project/oxabl/commit/bf6b5ff445ef260e30e4ee59b63935feb6908534))
* **parser:** keep NO-UNDO written after VIEW-AS or SIZE ([2591b7c](https://github.com/oxabl-project/oxabl/commit/2591b7ce0aacff2ce733cd3f40c7761e9686a419))
* **parser:** keep the expressions that carry class and program edges ([cf051a0](https://github.com/oxabl-project/oxabl/commit/cf051a05a9fbc4dd8aa380cefd9691f56ac5ac09))
* **parser:** model CREATE CALL as a handle create ([60ad8b4](https://github.com/oxabl-project/oxabl/commit/60ad8b4e97aa0805afb87f21ce393763a3edf410))
* **parser:** model DYNAMIC-NEW as a function call ([26b77f2](https://github.com/oxabl-project/oxabl/commit/26b77f25d442080c8c74246215526b72b487ce39))
* **parser:** parse UNDO, RETURN NO-APPLY ([5e03314](https://github.com/oxabl-project/oxabl/commit/5e033140b2d22fc496eee5dc4fd04e6396e137d3))
* **parser:** stop an unclosed generic bracket at the statement end ([0b2d4c0](https://github.com/oxabl-project/oxabl/commit/0b2d4c05e1817bf04b68ddd776c1baf0d474bbb6))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 1.0.0 to 2.0.0
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_lexer bumped from 1.0.1 to 1.0.2
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.5.2 to 0.6.0
    * oxabl_workspace bumped from 1.0.3 to 2.0.0

## [1.0.4](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v1.0.3...oxabl_parser-v1.0.4) (2026-10-07)


### Bug Fixes

* **formatter:** restore idempotency and value preservation, and fix four indent bugs ([1ba5c2f](https://github.com/oxabl-project/oxabl/commit/1ba5c2f20790e4aa90ec92fc8b500b9cd880616b))
* **parser:** give CATCH and FINALLY blocks their real source span ([5c9013e](https://github.com/oxabl-project/oxabl/commit/5c9013e70e389863a5ecd4d6d08bc36fb7226109)), closes [#201](https://github.com/oxabl-project/oxabl/issues/201)
* **parser:** give the DO block of an ON trigger its real span ([6006075](https://github.com/oxabl-project/oxabl/commit/6006075eda7717a7ceaf52c51f3468ef1281c95f))
* **parser:** skip the FIELDS and EXCEPT phrase of a FOR EACH record ([db20011](https://github.com/oxabl-project/oxabl/commit/db200111d5160a37fca21acc4f2f8a2db526451e)), closes [#202](https://github.com/oxabl-project/oxabl/issues/202)

## [1.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v1.0.2...oxabl_parser-v1.0.3) (2026-09-21)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.5.1 to 0.5.2
    * oxabl_workspace bumped from 1.0.2 to 1.0.3

## [1.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v1.0.1...oxabl_parser-v1.0.2) (2026-08-14)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.5.0 to 0.5.1
    * oxabl_workspace bumped from 1.0.1 to 1.0.2

## [1.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v1.0.0...oxabl_parser-v1.0.1) (2026-08-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.0.0 to 1.1.0
    * oxabl_lexer bumped from 1.0.0 to 1.0.1
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.4.0 to 0.5.0
    * oxabl_workspace bumped from 1.0.0 to 1.0.1

## [1.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v0.6.0...oxabl_parser-v1.0.0) (2026-08-04)


### ⚠ BREAKING CHANGES

* `SymbolTable::inherited_member_type` and `record_inherited_member_type` are removed; read `Symbol::data_type`.
* **semantic:** UnresolvedReason gains NotFoundInWorkspace and Unknowable. An exhaustive match on it will no longer compile. Both are skip-listed by every lint rule, so no diagnostic changes.
* **api:** `oxabl::parse`, `oxabl::analyze`, `oxabl::analyze_with_fs`, and `oxabl_formatter::format_source` are deprecated in favor of their `try_*` siblings. They still compile and behave identically; callers denying deprecation warnings will need to migrate or allow them.
* **api:** the `oxabl` umbrella no longer glob-re-exports its sub-crates at the crate root; consumers use the named modules (e.g. `oxabl::ast::Statement`). `oxabl_parser` no longer exposes its `skip_to_*` recovery helpers or its `expressions`/`statements` modules.

### Features

* **api:** curated public facade + parse() convenience ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#113](https://github.com/oxabl-project/oxabl/issues/113)) ([dd496e0](https://github.com/oxabl-project/oxabl/commit/dd496e080212462b2d7463dd172a59806764b589))
* **api:** diagnostic renderer, Display, and serde on the diagnostic family ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#114](https://github.com/oxabl-project/oxabl/issues/114)) ([0681257](https://github.com/oxabl-project/oxabl/commit/068125785a379b1ba5d0a5ec59b71138841d5312))
* **api:** panic-safe parse, analyze, and format entry points, and browser crash recovery ([#135](https://github.com/oxabl-project/oxabl/issues/135)) ([2e87258](https://github.com/oxabl-project/oxabl/commit/2e8725842c6ed1266607b36023a6b58f4c289ad0))
* **ast:** add NodeId to Expression via wrapper struct (phase 1b) ([be6abe4](https://github.com/oxabl-project/oxabl/commit/be6abe4b9e2febd53ac6b74649b55a094fbf87b8))
* **ast:** add NodeId to Statement via wrapper struct (Phase 1a) ([ad6ac60](https://github.com/oxabl-project/oxabl/commit/ad6ac60178f96be72783c0b36dabc6e8989fae8b))
* **ast:** comment side-table on Program + blank-line detection ([#92](https://github.com/oxabl-project/oxabl/issues/92)) ([2d6b92e](https://github.com/oxabl-project/oxabl/commit/2d6b92e9f4e4770cbb5bdef70778345760d8d459))
* **ast:** full-fidelity spans on AST wrapper nodes ([#91](https://github.com/oxabl-project/oxabl/issues/91)) ([2e774b1](https://github.com/oxabl-project/oxabl/commit/2e774b1338bd9c9ff0db014e2cdc238db10801a7))
* **bench:** add preprocessor benchmark suite ([1e14fa7](https://github.com/oxabl-project/oxabl/commit/1e14fa77621a747518290e8ec9137bbaf154ccd8))
* capture SHARED/NEW SHARED flags on variable, temp-table, and buffer defines ([04abd6c](https://github.com/oxabl-project/oxabl/commit/04abd6c4860d6b3c0049a08c258b65c044b6e3b5))
* capture SHARED/NEW SHARED flags on variable, temp-table, and buffer defines ([2be6087](https://github.com/oxabl-project/oxabl/commit/2be60876efbe135278129e0f282e99794f3de1b9))
* close residual LINT0001 language-coverage gaps ([#58](https://github.com/oxabl-project/oxabl/issues/58)) ([b3124fd](https://github.com/oxabl-project/oxabl/commit/b3124fdf3fe6c60472e94e5d6fa4f63b3e84d1a1))
* judge the cross-file population, and drain the top of the unmodelled-statement suppression ([#153](https://github.com/oxabl-project/oxabl/issues/153)) ([a1e03e6](https://github.com/oxabl-project/oxabl/commit/a1e03e6e1484ebd1bf3a7e6b194c74df8affbc4b))
* seed full ABL system-handle set for LINT0001 ([b461dd7](https://github.com/oxabl-project/oxabl/commit/b461dd7336ff86cdedc874131ef7587933e1d121))
* **semantic:** the cross-file resolution seam, with the rules held still ([#146](https://github.com/oxabl-project/oxabl/issues/146)) ([3cee2c0](https://github.com/oxabl-project/oxabl/commit/3cee2c0a032c3e9d8176ca2740ed9c065e84824e))


### Bug Fixes

* ADM2 mid-line &IF ([#65](https://github.com/oxabl-project/oxabl/issues/65)) and xp-property BUFFER-FIELD path ([#66](https://github.com/oxabl-project/oxabl/issues/66)) ([#67](https://github.com/oxabl-project/oxabl/issues/67)) ([872c741](https://github.com/oxabl-project/oxabl/commit/872c7411bdd0d9d8a91a695993fbc390f159ebe6))
* bind FUNCTION signature params into function scope ([#68](https://github.com/oxabl-project/oxabl/issues/68)) ([#70](https://github.com/oxabl-project/oxabl/issues/70)) ([8699d86](https://github.com/oxabl-project/oxabl/commit/8699d86109b9e0035693a1db51c8423e3bf74ea9))
* credit table reads in buffer, empty-table, and query forms ([#130](https://github.com/oxabl-project/oxabl/issues/130)) ([#138](https://github.com/oxabl-project/oxabl/issues/138)) ([6e39138](https://github.com/oxabl-project/oxabl/commit/6e3913885f513af727b1aee14973ff7936518132))
* eliminate unused-variable false positives from block-body parse errors ([#79](https://github.com/oxabl-project/oxabl/issues/79)) ([#80](https://github.com/oxabl-project/oxabl/issues/80)) ([e653c36](https://github.com/oxabl-project/oxabl/commit/e653c365373827ab7ec782776e987331732d8694))
* expand undefined {&macro} references to empty string ([3397101](https://github.com/oxabl-project/oxabl/commit/3397101f82cbf5cb405dd9c2a954c25896a4d403))
* **parser:** stamp full-extent spans on IF/ELSE block branches ([#97](https://github.com/oxabl-project/oxabl/issues/97)) ([6ed9268](https://github.com/oxabl-project/oxabl/commit/6ed926825b5cb44cd7aa2cbed2ef4d622d413186))
* silence LINT0001 for MAX/MIN/ABS/VALUE, NO-APPLY, lock method args ([1e997d2](https://github.com/oxabl-project/oxabl/commit/1e997d201e9d42a0240ca9958523c9c98085e4f4))
* stop three lint rules reporting variables that unmodelled statements touch ([#137](https://github.com/oxabl-project/oxabl/issues/137)) ([28c0a1e](https://github.com/oxabl-project/oxabl/commit/28c0a1e92950596d815acbb654c871036c4ed6b1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 0.5.0 to 1.0.0
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_lexer bumped from 0.4.1 to 1.0.0
  * dev-dependencies
    * oxabl_preprocessor bumped from 0.3.1 to 0.4.0
    * oxabl_workspace bumped from 0.4.0 to 1.0.0

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v0.5.0...oxabl_parser-v0.6.0) (2026-04-16)


### Features

* **common:** add FileId, FileSet, FileSpan, and Diagnostic types ([4df4d45](https://github.com/oxabl-project/oxabl/commit/4df4d45443a18b890eced304cb2e65b11151fe63))


### Bug Fixes

* **cargo:** bump versions ([1ac918e](https://github.com/oxabl-project/oxabl/commit/1ac918eec08c73ddc04ada8e1e16a6956cd3c102))
* **lexer,parser:** smart backslash-escape-quote and NEXT-PROMPT statement ([0f22c76](https://github.com/oxabl-project/oxabl/commit/0f22c769d1c35a8142ecb1a93531f1292daf09a0))
* **parser:** accept preprocessor ref as METHOD access modifier and FORWARD declarations ([3ea22f8](https://github.com/oxabl-project/oxabl/commit/3ea22f8e2fd9ac5b4bdb96e2c22d2aec0c6d0850))
* **parser:** bind ELSE across undefined preprocessor placeholder ([88487e7](https://github.com/oxabl-project/oxabl/commit/88487e7314947c9f49e7b8cecf461b24d0fc511b))
* **parser:** consume stray &endif/&else/&elseif at statement level ([4f2f3ac](https://github.com/oxabl-project/oxabl/commit/4f2f3ace9f92be170be8617d5470ebf946928b40))
* **parser:** expose expect_period helper and skip preprocs in DEFINE shared ([2856970](https://github.com/oxabl-project/oxabl/commit/28569704722f0cb0c969754172591dc098c52d75))
* **parser:** generic class types and keyword member names ([115ff6c](https://github.com/oxabl-project/oxabl/commit/115ff6c05ff000bba5b86d71eead1cc141bdbba9))
* **parser:** handle absolute paths in RUN and DELETE ALIAS statements ([f79db5d](https://github.com/oxabl-project/oxabl/commit/f79db5d06611da2ee52472b18721f5bafc450c03))
* **parser:** handle compound preprop names in DATASET expressions and FOR EACH buffers ([d65776d](https://github.com/oxabl-project/oxabl/commit/d65776dc27cee5812b70144d30b9419c68cbee00))
* **parser:** handle EDITING: sub-blocks in UPDATE/SET/PROMPT-FOR statements ([4285ca1](https://github.com/oxabl-project/oxabl/commit/4285ca1de4840ff92b5df2097a3afdaa369e3ecb))
* **parser:** handle embedded SQL, widget colon-exprs, bare field access, and ASSIGN gaps ([f300b58](https://github.com/oxabl-project/oxabl/commit/f300b584bf712011cca327529fa767c1d886152a))
* **parser:** handle implicit output, widget attrs, bare field access, and assign gaps ([ed66678](https://github.com/oxabl-project/oxabl/commit/ed66678bab364f9deb77e7c96f725404fa3e789a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 0.4.0 to 0.5.0
    * oxabl_lexer bumped from 0.4.0 to 0.4.1

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v0.4.0...oxabl_parser-v0.5.0) (2026-04-13)


### Features

* **ast:** add dataset/data-source AST types and lexer keywords ([96d0416](https://github.com/oxabl-project/oxabl/commit/96d041669d0b2c4b20d14fe40503b11079e4b345))
* **bench:** expand benchmark suite to cover parser, lexer scenarios, and source map ([18c6681](https://github.com/oxabl-project/oxabl/commit/18c6681ab28e2097fdff15c647841d95ff49fb51))
* **bench:** expand benchmark suite to parser, lexer scenarios, and source map ([36abc32](https://github.com/oxabl-project/oxabl/commit/36abc32aebd88514f1fcd203b9da0c9a4eb3d88a))
* **lexer:** add OO-ABL keyword Kind variants ([2380ac8](https://github.com/oxabl-project/oxabl/commit/2380ac8b856175931097d9d2703f0b60ba9b7f11))
* **lexer:** add OO-ABL keyword Kind variants ([c3977f4](https://github.com/oxabl-project/oxabl/commit/c3977f46987e5255766b2c384dc1499cac592364))
* **parser:** add database manipulation statements ([8428b93](https://github.com/oxabl-project/oxabl/commit/8428b93b8848864fc52ec6f95310184130f7c3a8))
* **parser:** add database manipulation statements ([404e85c](https://github.com/oxabl-project/oxabl/commit/404e85c91a57f5f7244cb1680f05d4f5ed0bb1e7))
* **parser:** add dataset and data-source parsing support ([ae26e42](https://github.com/oxabl-project/oxabl/commit/ae26e428db7022c864bde37b877e1f7021ca1b0c))
* **parser:** add dataset benchmark fixture and apply formatting ([e2510d5](https://github.com/oxabl-project/oxabl/commit/e2510d582b67d7906fde12ba94a91ba341c424c4))
* **parser:** add dataset, data-source, and XML/serialize parsing ([356d658](https://github.com/oxabl-project/oxabl/commit/356d6587d6961d1fbc7f2fdbc49cfdc6564b3268))
* **parser:** Add include file reference parsing ([28cba6b](https://github.com/oxabl-project/oxabl/commit/28cba6b250247e2936c3a19e711465145189e7fe))
* **parser:** add ON trigger and TRIGGER PROCEDURE statement parsing ([0ec08d3](https://github.com/oxabl-project/oxabl/commit/0ec08d30a6f927ff11e54a0cfc2c53c68e8d0af6))
* **parser:** add ON trigger and TRIGGER PROCEDURE statement parsing ([6dfffdc](https://github.com/oxabl-project/oxabl/commit/6dfffdcac671142290109f13294499ba14e8fac7))
* **parser:** add OO-ABL support ([5c3b2fb](https://github.com/oxabl-project/oxabl/commit/5c3b2fb9269db4dfeaca7d9d041dd8f9424f8bdf))
* **parser:** add OO-ABL support (CLASS, METHOD, PROPERTY, INTERFACE) ([f2ec7a5](https://github.com/oxabl-project/oxabl/commit/f2ec7a5587330fd7c7a0909c752c0478e78fae02))
* **parser:** add preprocessor statement parsing ([a2f82fd](https://github.com/oxabl-project/oxabl/commit/a2f82fd7032dda5fc7c27c3dccead1cf652eec17))
* **parser:** add preprocessor statement parsing ([eea5606](https://github.com/oxabl-project/oxabl/commit/eea560646d49c24614f9bce123432523781defe1))
* **parser:** add PUBLISH/SUBSCRIBE/UNSUBSCRIBE and DEFINE EVENT parsing ([4eb3af4](https://github.com/oxabl-project/oxabl/commit/4eb3af451f99bf02512e5799b9c25bfd1d0336e7))
* **parser:** add PUBLISH/SUBSCRIBE/UNSUBSCRIBE and DEFINE EVENT parsing ([233af8c](https://github.com/oxabl-project/oxabl/commit/233af8ca8df241e00606241a38b8aaed5e86871c))
* **parser:** add stream and frame parsing ([e959ffd](https://github.com/oxabl-project/oxabl/commit/e959ffd74e5a2459800eb076a4e19547d3b3ae70))
* **parser:** add stream and frame parsing ([8182d4e](https://github.com/oxabl-project/oxabl/commit/8182d4e1b952d7de365348469b9d69ba2a9e599c))
* **parser:** handle real-world ABL patterns ([15b4405](https://github.com/oxabl-project/oxabl/commit/15b4405e906e6d4dd1c9853590885a212db12a47))
* **parser:** Support LIKE syntax in DEFINE VARIABLE, DEFINE PARAMETER, and VAR ([edf3b84](https://github.com/oxabl-project/oxabl/commit/edf3b8463dc6b32afb564352546b4312877fdcf8))
* **parser:** Support LIKE syntax in DEFINE VARIABLE, DEFINE PARAMETER, and VAR ([dbb1fdf](https://github.com/oxabl-project/oxabl/commit/dbb1fdf325c9dc77ecd89437d74ac2cf03986021))


### Bug Fixes

* **ast, lexer:** resolved some code breakage from the last merge ([f7b44d3](https://github.com/oxabl-project/oxabl/commit/f7b44d37474515ff00c0865d3a6a462af7966ff8))
* **lexer,parser:** &ANALYZE-SUSPEND, quoted procs, CAN-FIND OF, ACCUM label, string :n ([259ea59](https://github.com/oxabl-project/oxabl/commit/259ea594b8d21d5f4fb1cf39aef2ba098584ef73))
* **lexer,parser:** allow '$' in identifiers; add Compile to can_be_identifier; EXTENT before LIKE in temp-table field ([85bf3e4](https://github.com/oxabl-project/oxabl/commit/85bf3e4d083aa51af4706bbcda5377ed4578f22f))
* **lexer,parser:** backslash line-continuation, Add/Write/Save as method names ([92ff17a](https://github.com/oxabl-project/oxabl/commit/92ff17aaeac22cffe4a0ea65372c25e8f2677720))
* **lexer,parser:** backslash string escapes, ASSIGN FRAME clause ([4a9874b](https://github.com/oxabl-project/oxabl/commit/4a9874b6816dd9a5c7c8870260adf4114b3b8454))
* **lexer,parser:** nested include braces, GET/CREATE WIDGET-POOL, VIEW-AS TEXT ([794b1ca](https://github.com/oxabl-project/oxabl/commit/794b1cac9cebb25e12c85006c5ac0fc91d5dde6f))
* **lexer,parser:** tilde line-continuation in skip_whitespace, Progress.* class type ([f6914bf](https://github.com/oxabl-project/oxabl/commit/f6914bf725b0c2a3cfccdadef7a552abcb81de88))
* **lexer,parser:** trailing-minus numbers, MESSAGE AUTO-RETURN modifier ([0829044](https://github.com/oxabl-project/oxabl/commit/0829044eb0967d24ccb948ccc7715c764b54dc5a))
* **parser,lexer:** handle :U1 format suffix, ACCUM statement, and REPOSITION-TO-ROW method calls ([067ac61](https://github.com/oxabl-project/oxabl/commit/067ac61d349a4abc3b3055496cd065a92c7036d5))
* **parser,lexer:** handle more real-world patterns ([36c94a9](https://github.com/oxabl-project/oxabl/commit/36c94a9bfa104666c0b760803da98d56f2af89ab))
* **parser:** accept preprocessor references as identifiers ([61544d7](https://github.com/oxabl-project/oxabl/commit/61544d7106c7bd3db0c1f520779fb2e52143b1af))
* **parser:** ACCUM expression with qualified fields and BY clause ([9941171](https://github.com/oxabl-project/oxabl/commit/9941171f994da08fc8f733c2f94f60fa3a03a283))
* **parser:** add GET-KEY-VALUE skip and LOAD/UNLOAD/USE registry statement handlers ([1b0fcec](https://github.com/oxabl-project/oxabl/commit/1b0fcec7b0bf5e4e2efbc158c8c9c0fbdaf3c4b7))
* **parser:** add Kind::Returns to can_be_identifier ([1334743](https://github.com/oxabl-project/oxabl/commit/13347434186a0f4f28d1cb39bf266c7c4230f63c))
* **parser:** add KwEnum and Database to can_be_identifier ([5963464](https://github.com/oxabl-project/oxabl/commit/5963464de5d77a3379b9c6a73a3c8ae9495351d1))
* **parser:** add new keywords to can_be_identifier ([71a8406](https://github.com/oxabl-project/oxabl/commit/71a84063ac5bc2ce7db38c502e7b7b759ca87ba6))
* **parser:** add THROW statement and ON phrase support ([668fd45](https://github.com/oxabl-project/oxabl/commit/668fd4543479358e0be21318b95f6c955894f13d))
* **parser:** add Xref/XrefXml to can_be_identifier for COMPILE member access ([6b3d050](https://github.com/oxabl-project/oxabl/commit/6b3d0504e4cf4d278952ee1e38c42ce8e2791482))
* **parser:** allow DATA-SOURCE as argument qualifier in method/function calls ([4bcd811](https://github.com/oxabl-project/oxabl/commit/4bcd8117d59061055ed8d7e941d5bbdbcae7b8d0))
* **parser:** allow ROWID/RECID as callable identifiers in expression position ([4bcf324](https://github.com/oxabl-project/oxabl/commit/4bcf324f466d2a70466a4d8b26401e2d5b20af47))
* **parser:** AMBIGUOUS predicate, DISABLE/ACCUMULATE/DOWN/OPEN statements, &THEN in IF ([d198ab0](https://github.com/oxabl-project/oxabl/commit/d198ab09f8ece12a0f9f55dddc9b1cdab11d0ac1))
* **parser:** APPLY/UPDATE/STATUS statements, UNDO THROW, DEFINE BUFFER preproc name ([6688f96](https://github.com/oxabl-project/oxabl/commit/6688f965d444705e39f3001f94de08d753f2eeef))
* **parser:** BigIntLiteral, Stream expression, DISPLAY WHEN/AT/VIEW-AS options ([185e475](https://github.com/oxabl-project/oxabl/commit/185e4754f2fd21222acf907de65fbe347c3d8935))
* **parser:** BROWSE name:attr expressions, IN FRAME/BROWSE in RUN args ([6af55d6](https://github.com/oxabl-project/oxabl/commit/6af55d6b58c2dbec105db3d14d54eb0dcc4851a6))
* **parser:** BUFFER-COPY EXCEPT order, LOCKED predicate, FOR EACH USE-INDEX lock re-check, ASSIGN WHEN, FRAME compound expr ([1dc9e7c](https://github.com/oxabl-project/oxabl/commit/1dc9e7c943662776837c4ca9fe70779a3327114e))
* **parser:** BY-REFERENCE modifier, inline IF, BELL, QUERY expr, END CASE, RELATION-FIELD ([5ad0fb7](https://github.com/oxabl-project/oxabl/commit/5ad0fb7cbde7c9e6a0479319d474fedaaffc185c))
* **parser:** CAN-FIND NO-WAIT, BUFFER-COMPARE USING/BINARY clauses ([944af81](https://github.com/oxabl-project/oxabl/commit/944af812a011868fc4771a5015c29cf3c28a466e))
* **parser:** CASE period separator, compound preprop identifiers, qualified relation-fields ([cb09025](https://github.com/oxabl-project/oxabl/commit/cb090252fc6464469c322b7c0142ebe9e57d7b4d))
* **parser:** COLOR/READKEY/UP statements, lock-type Preprop, interface signatures ([2bb8f40](https://github.com/oxabl-project/oxabl/commit/2bb8f40e8fd2975a2f5af97a5617abaa3e7174cd))
* **parser:** compound preprop names in identifier and expression positions ([03a139f](https://github.com/oxabl-project/oxabl/commit/03a139fd1802cb96e007652c52f1e532d07b7cf2))
* **parser:** consume optional NO-ERROR after ASSIGN statement ([759dd0c](https://github.com/oxabl-project/oxabl/commit/759dd0cf9dec11673ac1ea21146ef4439b637100))
* **parser:** db-qualified names, interface method signatures, AVAILABLE/FOR EACH dotted tables ([c86fe49](https://github.com/oxabl-project/oxabl/commit/c86fe49a6a39c7dfcacbc17eea89772f2e47220b))
* **parser:** DELETE/CREATE type prefixes, IMPORT/OS-DELETE stmts, .01 decimal literals ([0503d90](https://github.com/oxabl-project/oxabl/commit/0503d900476dc988528ca0d38eda3a8221bae06a))
* **parser:** dispatch CATCH/FINALLY before block-label heuristic ([1684cb6](https://github.com/oxabl-project/oxabl/commit/1684cb6101a0f62b5a7fe9e8d2b96f4aa312edc6))
* **parser:** DISPLAY @, FOR EACH WHILE, BUFFER-COPY qualified EXCEPT fields ([5d5d165](https://github.com/oxabl-project/oxabl/commit/5d5d16539915d0c7b377d05464d51c983dd0a1ba))
* **parser:** DISPLAY WHEN+WITH, implicit concat scope, EQ word operator in statements ([731ca66](https://github.com/oxabl-project/oxabl/commit/731ca66766cde7b672fd57f4ca2f5ed96e855613))
* **parser:** DO counting-loop TRANSACTION, CLOSE QUERY, FORMAT statement ([29e8402](https://github.com/oxabl-project/oxabl/commit/29e8402132dc4d75b99b00f59761fac9460031bb))
* **parser:** DO FOR/STOP-AFTER, GET() accessor, OS-COMMAND statement ([021ca6c](https://github.com/oxabl-project/oxabl/commit/021ca6cedfc7f29f8c6e739d7208145250325c3c))
* **parser:** DO preprop loop var, CASE WHEN OR logic, Kind::GetByte callable ([e8ec572](https://github.com/oxabl-project/oxabl/commit/e8ec572e1a2a9909149fb439149e479bd271ae8f))
* **parser:** DO WITH FRAME, OPEN/skip_to_statement_end, EQ in statement context ([ac0bffd](https://github.com/oxabl-project/oxabl/commit/ac0bffda1210494e55187d2a9ed730adbcd9b7d6))
* **parser:** DYNAMIC-FUNCTION expression and BUFFER-COMPARE EXCEPT clause ([5cccb56](https://github.com/oxabl-project/oxabl/commit/5cccb567efaf2a5dcdbccc1cd291e33cd1d3c3fa))
* **parser:** exclude Kind::Comment from is_word_kind to prevent class name over-consumption ([af095b1](https://github.com/oxabl-project/oxabl/commit/af095b1e77518e78bd1920e07e59f2af882e96eb))
* **parser:** extend parse_identifier to handle identifier{&suffix} compounds ([37408a2](https://github.com/oxabl-project/oxabl/commit/37408a269324144710cead1dc779f765b6ea728c))
* **parser:** EXTERNAL procedure, RETURN param, BREAK BY, identifier keywords ([fa2c220](https://github.com/oxabl-project/oxabl/commit/fa2c220d44a17c0cf293d1dcabf0923431d1298e))
* **parser:** field access on keyword-named fields (e.g. table.METHOD) ([ecf92fc](https://github.com/oxabl-project/oxabl/commit/ecf92fccb2b0042c8e4a634c0423461985bc21a3))
* **parser:** FINALLY/CATCH at program level, REPOSITION statement, DATASET compound expr, COPY-LOB/FORM field access, preprop macro statements ([4e28668](https://github.com/oxabl-project/oxabl/commit/4e28668afe66b628dcafbcd584b544d2bf3c44f4))
* **parser:** FIND USE-INDEX before lock, CREATE BUFFER string table, INITIAL array, OS-COPY ([f7b96af](https://github.com/oxabl-project/oxabl/commit/f7b96afff2708f9d7507550dd593b1dabb052f45))
* **parser:** FIND/DELETE preproc compound names, unary plus ([ce53167](https://github.com/oxabl-project/oxabl/commit/ce53167af047336f82887251db20b14cbd58e24d))
* **parser:** FOR EACH Preprop table, empty WHERE, EXTENT param, TABLE FOR, CONSTRUCTOR period ([9533db8](https://github.com/oxabl-project/oxabl/commit/9533db8b9a00fc11f7f62d0abbd82269fd4c6b5b))
* **parser:** FOR EACH TRANSACTION ordering, PRESELECT REPEAT, preproc compound names ([8091260](https://github.com/oxabl-project/oxabl/commit/8091260e864729541e3256fb56c02595d000acbc))
* **parser:** FUNCTION MAP TO, DISPLAY WHEN/TO, tilde line continuation in &DEFINE ([10c6494](https://github.com/oxabl-project/oxabl/commit/10c6494193e49da770fdbbdfb48433e77ffcec4c))
* **parser:** handle :: operator, query-off-end/available as identifiers, TABLE/include params ([7156f65](https://github.com/oxabl-project/oxabl/commit/7156f65d8a1f3c67cbf006b88ff9c95563bf6096))
* **parser:** handle access modifiers on property GET/SET accessors and method names as identifiers ([3d2e157](https://github.com/oxabl-project/oxabl/commit/3d2e157f0df8375cf18ee45b0d81195fc29c9121))
* **parser:** handle BUFFER params, method modifiers/forward-decls, dynamic/system keywords ([1c7ad75](https://github.com/oxabl-project/oxabl/commit/1c7ad758650dc28e0a2828fa9369a31ba535a02a))
* **parser:** handle compound preprop widget names in IN FRAME/BROWSE qualifiers ([014aff9](https://github.com/oxabl-project/oxabl/commit/014aff93089c8a31f5ea505a9814bc7cd40d2725))
* **parser:** handle CONSTRUCTOR STATIC and FRAME-NAME system variable ([bac6720](https://github.com/oxabl-project/oxabl/commit/bac67208acb0046d9b908db16fecd790638602d6))
* **parser:** handle cv/ directory ABL patterns (97.0% → 99.4%) ([7747efe](https://github.com/oxabl-project/oxabl/commit/7747efe7f9c46642fbd7cf1351570a5b4691582c))
* **parser:** handle Dataset.Fill dotted names, DATA-RELATION flag order, EXTENT {&...} ([f780b2f](https://github.com/oxabl-project/oxabl/commit/f780b2f9e9753f829ea33b37b29b1dcfa9b96ccc))
* **parser:** Handle DECIMALS clause in DEFINE VARIABLE, DEFINE PARAMETER, and TEMP-TABLE FIELD ([1fa56cd](https://github.com/oxabl-project/oxabl/commit/1fa56cda2ac0d3d9a957c8b80eeb2474fadb49e7))
* **parser:** Handle DECIMALS clause in DEFINE VARIABLE, DEFINE PARAMETER, and TEMP-TABLE FIELD ([28e207c](https://github.com/oxabl-project/oxabl/commit/28e207c2e7b98e9bb2e0f5820c9518320c2f5598))
* **parser:** handle DO counting loop IN FRAME clause and CREATE BUFFER dotted handle ([c149170](https://github.com/oxabl-project/oxabl/commit/c149170d0edc9faf27af7ce594277b2a10a148d2))
* **parser:** handle DOS/UNIX statements and numeric FORMAT values ([2c4c5a9](https://github.com/oxabl-project/oxabl/commit/2c4c5a9284d3b8f82ed8a47b71527de94f4cf5be))
* **parser:** handle dotnet/ ABL patterns (93.8% → 97.3%) ([dad04f8](https://github.com/oxabl-project/oxabl/commit/dad04f87c1bac2aafb9d6112a243b8e750a02e31))
* **parser:** handle edi/ ABL patterns (96.3% → 97.9%) ([fa7321e](https://github.com/oxabl-project/oxabl/commit/fa7321e16a5c1934bb9b480a3e51f2e72f112410))
* **parser:** handle EXPORT statement ([ad87813](https://github.com/oxabl-project/oxabl/commit/ad878136769959eeef625f352d0ed0ad8c6cafb3))
* **parser:** handle EXTENT qualifier on method and function return types ([38d2127](https://github.com/oxabl-project/oxabl/commit/38d2127494572ccbb2283e73b7f0b500586b600e))
* **parser:** Handle FORMAT/LABEL clause in DEFINE VARIABLE and DEFINE PARAMETER ([5c38a87](https://github.com/oxabl-project/oxabl/commit/5c38a871927734d32a3c62116e2f5ddef35e12d9))
* **parser:** Handle FORMAT/LABEL clause in DEFINE VARIABLE and DEFINE PARAMETER ([7aa437a](https://github.com/oxabl-project/oxabl/commit/7aa437a4af6bfd25c452704077b24f6f387266dd))
* **parser:** handle forms/ ABL patterns — 100% success rate ([c632143](https://github.com/oxabl-project/oxabl/commit/c63214379e98932156278475e80cea03b21e3b8c))
* **parser:** handle gl/ ABL patterns (96.0% → 97.7%) ([9f10b2a](https://github.com/oxabl-project/oxabl/commit/9f10b2a1504c3a86ff837b909d01161c99eb13c2))
* **parser:** handle ic/ ABL patterns (99.5% → 99.8%) ([cf86ebc](https://github.com/oxabl-project/oxabl/commit/cf86ebc1a2f445eee35c18e1ba39038ea438f63b))
* **parser:** handle inc/ ABL patterns (88.5% → 89.9%) ([7d4e82a](https://github.com/oxabl-project/oxabl/commit/7d4e82a12c9b205bd630204fddc20b7a220429a7))
* **parser:** handle LOCKED(), UNDO statement, VIEW/HIDE, FIND OF, NEW with direction args ([39e4723](https://github.com/oxabl-project/oxabl/commit/39e47234863592a835e23375dbdc60dfafc42e91))
* **parser:** handle many real-world ABL patterns ([386fbce](https://github.com/oxabl-project/oxabl/commit/386fbce593b5972586760d3f3f5872d76bf69d9a))
* **parser:** handle mf/ patterns — ACCUM form 2, NO-UNDO before LIKE, PRESELECT clauses, GROUP BY, OF after lock ([ba82762](https://github.com/oxabl-project/oxabl/commit/ba82762b893e43438cccbfdd8bd4af3ba8233153))
* **parser:** handle ms/ patterns — PROCESS EVENTS, SYSTEM-DIALOG, EXTERNAL proc, ON RETURN, stream preprop, terminal/input expr ([bd6b5cc](https://github.com/oxabl-project/oxabl/commit/bd6b5cc2ed439c604ee29a700002305a3f9cfa74))
* **parser:** handle NO-UNDO before LIKE, BUFFER-COMPARE SAVE, and FORM as FORMAT ([5d53c2d](https://github.com/oxabl-project/oxabl/commit/5d53c2daaa5436d2279ae3eca4ea6648fc32044a))
* **parser:** handle property INITIAL values, Kind::Set as method name, flexible no-undo/initial order ([861cb62](https://github.com/oxabl-project/oxabl/commit/861cb62edd296ccad0346dab8128aabf0a1e1bcc))
* **parser:** handle REPEAT TRANSACTION and comma-joined PRESELECT tables ([d423241](https://github.com/oxabl-project/oxabl/commit/d423241fea846a6f2cd4d8c47afb6d22880f0eb4))
* **parser:** handle reserved-keyword namespace prefixes in OO-ABL class names ([54c3bd0](https://github.com/oxabl-project/oxabl/commit/54c3bd051a73349a7a7aa8141fdd42cd8d50d9ee))
* **parser:** handle TABLE BIND params, DO STOP-AFTER expr, FUNCTION IN qualifier, OO method names ([f2bca7e](https://github.com/oxabl-project/oxabl/commit/f2bca7ea71c56cfb6bb2391721388a84aa1548a9))
* **parser:** handle UNIX field-access periods, CREATE ALIAS, and Preprop implicit args ([5ce8c80](https://github.com/oxabl-project/oxabl/commit/5ce8c80874056e583e030c98cf77b88f49825d3b))
* **parser:** handle VALIDATE clause in DELETE statement ([539acc3](https://github.com/oxabl-project/oxabl/commit/539acc34b81bde47429c13a5c7905fc17e794669))
* **parser:** handle VALUE(), class types, CREATE BUFFER/QUERY, BUFFER-COPY ASSIGN ([2a9a869](https://github.com/oxabl-project/oxabl/commit/2a9a8693471ebbac6c7dde248c5a4308608a725b))
* **parser:** Help/CurrentLanguage as identifiers, empty ELSE, interface method signatures ([794978f](https://github.com/oxabl-project/oxabl/commit/794978f5d425d710c47baab03025c9ea00f05a71))
* **parser:** IF...&THEN inside &ELSEIF condition returns condition early ([eb96767](https://github.com/oxabl-project/oxabl/commit/eb9676765224976b201e17cb0093125d294a66c0))
* **parser:** implicit comma after include-ref in RUN argument lists ([34e9f5a](https://github.com/oxabl-project/oxabl/commit/34e9f5a512aafba61c4010c476ac3bb6f85efb2c))
* **parser:** implicit string concat, RETURN as function return keyword, TRANSACTION in FOR EACH, INPUT/OUTPUT in function calls, SESSION:PARAM/NO-LOCK as identifiers ([e2cb004](https://github.com/oxabl-project/oxabl/commit/e2cb00402834967da5699674dd00fe68d13b6e0c))
* **parser:** implicit WHERE in FOR EACH when table name is a preprop macro ([e415ff9](https://github.com/oxabl-project/oxabl/commit/e415ff973a0ea8ac46385aab83e4a80e1017c57c))
* **parser:** include-ref params after direction keyword; CASE-SENSITIVE parameter option ([12e9cbf](https://github.com/oxabl-project/oxabl/commit/12e9cbf8525b4efe12e24d49bbb0020ca99cedc5))
* **parser:** INIT before type, FORMAT preprop, END PROCEDURE no-period, CAN-FIND USE-INDEX ([f48530f](https://github.com/oxabl-project/oxabl/commit/f48530f12691dc2dc258564f4c493d663c3c4221))
* **parser:** INPUT THROUGH with raw OS commands containing invalid tokens ([a1f303e](https://github.com/oxabl-project/oxabl/commit/a1f303ef6bb3fb7b0869d0335811e9ee51f5d3e1))
* **parser:** label detection with comments, WORKFILE field access, reposition-forward ([19fb5b7](https://github.com/oxabl-project/oxabl/commit/19fb5b72f99ce9b9e8d9e11c56f6b4b6addedf38))
* **parser:** LAST-EVENT/CONNECT as identifiers, WAIT-FOR/SET stmt, stream IO dots, ON frame widget ([fd11b4d](https://github.com/oxabl-project/oxabl/commit/fd11b4d770aea071cecf911a2314cd19e69aa0a2))
* **parser:** make trailing period optional after END CLASS ([b1bd360](https://github.com/oxabl-project/oxabl/commit/b1bd360a99b4c2bd3524589e9837014dee0e59f7))
* **parser:** ms/ round 2 — system vars, RELEASE/DELETE OBJECT, array extent, event names, CREATE VALUE ([a9a5b52](https://github.com/oxabl-project/oxabl/commit/a9a5b521885bfb3d0ad8f2973c5d4ef00fcf3497))
* **parser:** multiline function calls and ACCUM expression ([fd58549](https://github.com/oxabl-project/oxabl/commit/fd585495c16bc8c6f2cc9808ebe3caf85f9a5fa2))
* **parser:** multiple parser fixes for real-world ABL patterns ([f49bc4b](https://github.com/oxabl-project/oxabl/commit/f49bc4bdd50651435da69b47bce7bbe9296a0145))
* **parser:** NO-WAIT/SHARE-LOCK/EXCLUSIVE-LOCK as identifiers, NO-ERROR on expression stmts ([152c670](https://github.com/oxabl-project/oxabl/commit/152c67057d9a0e5b6315c2db8b3b14b4c3228d6c))
* **parser:** object method names, NO-ERROR in assignments, FINALLY in procedures ([f0d7c5f](https://github.com/oxabl-project/oxabl/commit/f0d7c5ffeb3248c414c5b8efc920ca72d4c0e42d))
* **parser:** PAGE/OS-CREATE-DIR statements and DISPLAY COLON specifier ([400fcf3](https://github.com/oxabl-project/oxabl/commit/400fcf320d0f3c657327598b19540ca5ab12c05f))
* **parser:** PAUSE statement, WITH FRAME in FOR EACH, TABLE/Parameter as identifiers ([f13b347](https://github.com/oxabl-project/oxabl/commit/f13b347dc6311f4eecbab7911fc748f22ee3b770))
* **parser:** preproc refs in DEFINE/expressions, BUFFER dynamic, DISPLAY AT/LABEL/SKIP ([c4cc0ef](https://github.com/oxabl-project/oxabl/commit/c4cc0ef857c553163100e3e68a900037de66b748))
* **parser:** QUIT statement, stream I/O trailing clauses, USING dotted name, OS-DIR expression ([45122dc](https://github.com/oxabl-project/oxabl/commit/45122dc46b9aa08799701a3460726af0e35b86c1))
* **parser:** reach 100% on api/ — DYNAMIC-NEW, compound assignments, property EXTENT, method body with period ([6115db5](https://github.com/oxabl-project/oxabl/commit/6115db52d9ea4a25a63c3048fd0c70702e8b9633))
* **parser:** require adjacency in is_field_access_ahead() ([4274343](https://github.com/oxabl-project/oxabl/commit/4274343b0d5f2be13dbd8e1c81bafb10e3e7de71))
* **parser:** require direct adjacency for compound preprop suffix ([c44de43](https://github.com/oxabl-project/oxabl/commit/c44de435b2ceea0a85818b622849dabc468b95b0))
* **parser:** restrict dotted proc-name suffix to safe identifiers; add Fill to can_be_identifier ([6453b4b](https://github.com/oxabl-project/oxabl/commit/6453b4b9a215fffea2065dbd7236aa3b51eb71d3))
* **parser:** RUN ON SERVER, TABLE-HANDLE in run args, function arg TABLE skip ([c1fbf1f](https://github.com/oxabl-project/oxabl/commit/c1fbf1fea7987b347eb22f7b22382218aa4d2730))
* **parser:** RUN path with digit-leading components, BY-REFERENCE in args, preprop macro invocations ([4e2c57e](https://github.com/oxabl-project/oxabl/commit/4e2c57e108c0a17179579122e03cdb9b88b4d0d1))
* **parser:** RUN statement clause ordering and trailing expression ([c716a3e](https://github.com/oxabl-project/oxabl/commit/c716a3ebdd4ad55c942b7d05584cdfd1fd4bcf5b))
* **parser:** same-line guard in parse_dotted_name; replication triggers support OLD BUFFER clause ([906547c](https://github.com/oxabl-project/oxabl/commit/906547c225c8cd43cc35e3db0a2108baef6fb64e))
* **parser:** silently consume orphaned END at top-level parse position ([9c0b857](https://github.com/oxabl-project/oxabl/commit/9c0b857475595b0eac325661e106186af0e55bdb))
* **parser:** Skip comment tokens during parsing ([34de788](https://github.com/oxabl-project/oxabl/commit/34de7882128dc846b433012d1a30fb4dec8c794a))
* **parser:** skip IncludeArgReference after DEFINE ([9b56134](https://github.com/oxabl-project/oxabl/commit/9b56134a2f783712671822e06a16bf7561db5208))
* **parser:** standalone preprop macros before block labels and statement boundaries ([e243c90](https://github.com/oxabl-project/oxabl/commit/e243c907f291380124925a14fc25601ebbab5cea))
* **parser:** treat standalone preprop macros as terminated when followed by statement-starting keyword ([e9c038b](https://github.com/oxabl-project/oxabl/commit/e9c038b1798fe9532eead2cab0ab7b8de0035fce))
* **parser:** TRIGGERS lexes as Kind::Triggers not Kind::Identifier; VMS statement support ([677948c](https://github.com/oxabl-project/oxabl/commit/677948ca9e76c6bd6e3d87e1f860826c2dffdcba))
* **parser:** UI widgets, DEFINE FRAME, numeric labels, CLEAR/HIDE, SIZE keyword ([ab5eb21](https://github.com/oxabl-project/oxabl/commit/ab5eb213bd115a1ab07e018a35809d027e51723f))
* **parser:** UNDO RETURN expr, ACCUM parenthesized field, OS-RENAME skip ([b313c49](https://github.com/oxabl-project/oxabl/commit/b313c49bb6e0a71bbb832122fc013c2ed4dfef33))
* **parser:** UPDATE as identifier, 'in' data type abbrev, IN FRAME assign clause ([c18939b](https://github.com/oxabl-project/oxabl/commit/c18939b0c20308e4887039258992637a51f09325))
* **parser:** USING FROM clause, ThisObject, class name dots, ABSTRACT after name ([81b8e1a](https://github.com/oxabl-project/oxabl/commit/81b8e1ae1ba76f8594448dcca0a5ad5b096a07fb))
* **parser:** VAR type-name syntax supports class type identifiers ([0d1309f](https://github.com/oxabl-project/oxabl/commit/0d1309f769601c3452aeb6bb8689044eb3daf1af))
* **parser:** widget attributes, IN FRAME/BROWSE qualifiers, ENABLE, empty args ([e8ffef3](https://github.com/oxabl-project/oxabl/commit/e8ffef327795b529e4533f24f1ed0a0359377807))
* **parser:** widget keyword attribute access and include-arg-ref member assignment ([52899d3](https://github.com/oxabl-project/oxabl/commit/52899d35a1886e365eddbadbce633ce7ebba5e27))


### Performance Improvements

* **lexer,parser:** pre-allocate token Vec, SmallVec for AssignPair, ternary fast-path ([230fff9](https://github.com/oxabl-project/oxabl/commit/230fff913a04cdd4c5114769575a1e334a09e1ae))
* **lexer,parser:** pre-allocate token Vec, SmallVec for AssignPair, ternary fast-path ([e1f1e37](https://github.com/oxabl-project/oxabl/commit/e1f1e375077644e4ad12bb64156244628f0637d7))
* **lexer:** eliminate heap allocations in keyword matching ([2fa1b87](https://github.com/oxabl-project/oxabl/commit/2fa1b87f9c7bb37ea3fa699a9e4073a34d8c5226))
* **lexer:** eliminate heap allocations in keyword matching ([c7553f7](https://github.com/oxabl-project/oxabl/commit/c7553f7d46f0867c43794e7afdd65eb31795953b))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 0.4.0 to 0.5.0
    * oxabl_lexer bumped from 0.3.1 to 0.4.0

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v0.3.1...oxabl_parser-v0.4.0) (2026-04-04)


### Features

* **parser:** Add ASSIGN statement and FUNCTION definition support ([5f85a32](https://github.com/oxabl-project/oxabl/commit/5f85a323a572a36b3c2206bbc5eaddb37bcc57f0))
* **parser:** Add ASSIGN statement and FUNCTION definition support ([e1308a1](https://github.com/oxabl-project/oxabl/commit/e1308a1af9f5f4cb90bfb1be4626028d4bfc0970))
* **parser:** Add CATCH, FINALLY, and THROW support ([193a410](https://github.com/oxabl-project/oxabl/commit/193a410fc78869bff108e1316ee58e243809a863))
* **parser:** Add CATCH, FINALLY, and THROW support ([c97bd34](https://github.com/oxabl-project/oxabl/commit/c97bd347d8a629675767aeb93abde8e8ec585f8a))
* **parser:** Add error recovery with Program type and synchronize() ([7286eda](https://github.com/oxabl-project/oxabl/commit/7286eda62877fc172ea77d4b9c96fd9e87cf2725))
* **parser:** Add error recovery with Program type and synchronize() ([1e59952](https://github.com/oxabl-project/oxabl/commit/1e59952a90a8380ce745d033403e16bef5ac0887))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 0.3.0 to 0.4.0

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v0.3.0...oxabl_parser-v0.3.1) (2026-04-03)


### Bug Fixes

* add versions to deps ([0d1b3d9](https://github.com/oxabl-project/oxabl/commit/0d1b3d951b3ce8b2f617c9b328644fad2ce1a551))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_lexer bumped from 0.3.0 to 0.3.1

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v0.2.0...oxabl_parser-v0.3.0) (2026-04-03)


### Features

* **workspace:** Add publish job to release workflow and add required fields to crates ([e819219](https://github.com/oxabl-project/oxabl/commit/e81921955ff078af912aa3e590673ffe3ed576fa))
* **workspace:** Add publish job to release workflow and add required… ([439b2f5](https://github.com/oxabl-project/oxabl/commit/439b2f5397bc899948fd38227fe98f7b667c18db))

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v0.1.0...oxabl_parser-v0.2.0) (2026-04-03)


### Features

* **ast,parser:** add initial AST literal types and token conversion ([f4ce601](https://github.com/oxabl-project/oxabl/commit/f4ce601f564e5d89e15f8d983cb459e3ff0e968a))
* **oxabl:** Initial commit, includes oxabl, oxabl_lexer, oxable_parser ([a21760b](https://github.com/oxabl-project/oxabl/commit/a21760b5b749d3ff1f810c42ec941433d02fe675))
* **parser, ast:** Added IF statements ([27f374b](https://github.com/oxabl-project/oxabl/commit/27f374b221c953f1f534a1776c0116c2d1fb6fb5))
* **parser, ast:** Added loop control ([2c88f00](https://github.com/oxabl-project/oxabl/commit/2c88f00c1edf86144ba996fa305a0898c42de9e7))
* **parser, ast:** Added postfix expressions ([35a1336](https://github.com/oxabl-project/oxabl/commit/35a1336ec9068408d6ceaccb5128b685f68533d4))
* **parser, ast:** Added support for CASE statements ([26f56e8](https://github.com/oxabl-project/oxabl/commit/26f56e81b8e35dbc7d78f3abc8c0466778786e0a))
* **parser, ast:** Began procedure parsing support ([6d6af23](https://github.com/oxabl-project/oxabl/commit/6d6af2373d13d71b0c9f5e708713891e87968d48))
* **parser, ast:** Do block and loop parsing ([f572747](https://github.com/oxabl-project/oxabl/commit/f5727477de3ecd3ab5ec2388e1b92739d146c5b7))
* **parser, ast:** Function Calls ([13c3460](https://github.com/oxabl-project/oxabl/commit/13c34602d03c20fc1adc493ec63fdc5bec7e4ce7))
* **parser, ast:** Simple statement support ([23ff400](https://github.com/oxabl-project/oxabl/commit/23ff4005a2f65d67990aec25a1bad40cc14894ad))
* **parser,ast:** Find statement support ([00db56e](https://github.com/oxabl-project/oxabl/commit/00db56ed11836cd04bd1717d3e8bd1914d3aa0cc))
* **parser,expressions:** Parentheses, Unary, literals ([513aabf](https://github.com/oxabl-project/oxabl/commit/513aabf2873432815b4b9f950cbecfab3e3fdb59))
* **parser:** Add DISPLAY and MESSAGE statement support ([76cdf7b](https://github.com/oxabl-project/oxabl/commit/76cdf7b6287d2cfbc1a387acef428a08cd77c312))
* **parser:** Add parse additive and multiplicative, more tests ([5989a3b](https://github.com/oxabl-project/oxabl/commit/5989a3bfab9757203b908591d458043c20938cad))
* **parser:** Add PERSISTENT, ASYNCHRONOUS, INPUT-OUTPUT, and RUN IN SUPER support ([facd229](https://github.com/oxabl-project/oxabl/commit/facd229d7ad6bea05d86cb310b3c757e37129a3d))
* **parser:** Added variable definition statements ([53b7b1d](https://github.com/oxabl-project/oxabl/commit/53b7b1ddbca915b473f405b39988461f5d9c882c))
* **parser:** Began expressions ([1aeaf88](https://github.com/oxabl-project/oxabl/commit/1aeaf88d157e50b026e18ab728453a0a3e00363e))
* **parser:** Can parse longer expressions ([a275c87](https://github.com/oxabl-project/oxabl/commit/a275c87339c1c16c94b42dd6fa5ea4e9e6555eec))
* **parser:** Complete RUN statement parsing with tests ([3fe1347](https://github.com/oxabl-project/oxabl/commit/3fe134791ffe72f65971ef248647070d70a988df))
* **parser:** Complete RUN statement support ([1cc7fa5](https://github.com/oxabl-project/oxabl/commit/1cc7fa5eef4222c1fba4346e5287e07f1f3aab23))
* **parser:** Created parser.rs with struct and AST navigation methods ([e323e8c](https://github.com/oxabl-project/oxabl/commit/e323e8c342cd5c111453ac79e1ff63acc98ec1fc))
* **parser:** Finished procedure and input/output parameter support ([138a24a](https://github.com/oxabl-project/oxabl/commit/138a24a748e7565a94e5c75565fcb07be704122a))
* **parser:** Finished token to literal, added tests for each literal type ([236b230](https://github.com/oxabl-project/oxabl/commit/236b230b7cce84f329719a6bbaded04160898cce))
* **parser:** Finished token to literal, added tests for each literal type ([#2](https://github.com/oxabl-project/oxabl/issues/2)) ([9846c9d](https://github.com/oxabl-project/oxabl/commit/9846c9d1d5ac246e000d98d976af4245b31d0258))
* **parser:** Modulo, Identifiers, Comparison, Logical ([b59575b](https://github.com/oxabl-project/oxabl/commit/b59575bc0b78337327938c942120680e3ff8d1f0))
* **parser:** Parse ternary, %, more tests ([2e88e02](https://github.com/oxabl-project/oxabl/commit/2e88e02952d794f8bc2b4496073b874a6c5b9c50))
* **parser:** reduce repetative code with expect_kind ([2fcdd4b](https://github.com/oxabl-project/oxabl/commit/2fcdd4bb1ac5e9706034512152cee29245525f0d))
* **parser:** Started on RUN statement support ([31b5c9a](https://github.com/oxabl-project/oxabl/commit/31b5c9ae847408f3eb14fe67df74dbb5063c9431))
* **paser, lexer, ast:** WIP, adding for each and lock type support ([81e12b2](https://github.com/oxabl-project/oxabl/commit/81e12b2cdb5890a97c588de12c958d17c01780db))


### Bug Fixes

* clippy warnings ([9f684c6](https://github.com/oxabl-project/oxabl/commit/9f684c6249468661cb30f177f796a3e6331e2e97))
* **parser,ast,lexer:** Mod, Comparison Operators ([e33134d](https://github.com/oxabl-project/oxabl/commit/e33134d0ec3a725a3e976b8a374d164aac8eb1ac))
* **parser,ast:** Restore green build — rename typo, remove debug prints, wire RUN dispatch ([f0f6db0](https://github.com/oxabl-project/oxabl/commit/f0f6db0cdc9b92d47264f78abc06ada6fadc964f))
* **parser:** Fix test with missing import ([221596f](https://github.com/oxabl-project/oxabl/commit/221596f2896a3d212c7ad563c2bea6c8a3539eeb))
* **parser:** Handle COLUMN-LABEL in DISPLAY items, remove unused import ([66d7a26](https://github.com/oxabl-project/oxabl/commit/66d7a264a93d0d40ae62f586cbfb591771ce5e7c))
