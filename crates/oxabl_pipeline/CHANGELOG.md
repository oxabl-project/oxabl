# Changelog

## [10.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v9.0.0...oxabl_pipeline-v10.0.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* **build:** the compile key and the environment identity are v2, so every unit compiles once and no v1 cache entry is used.
* **lint:** code that builds `StatementKind::Class` or `StatementKind::Interface`, or matches them without `..`, must name the new fields.
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943))

### Features

* **build:** keep the users of a class whose signature did not change ([#993](https://github.com/oxabl-project/oxabl/issues/993)) ([295e17a](https://github.com/oxabl-project/oxabl/commit/295e17a096ba9ee7715a9078ce96073d0d2a40a6))
* **builtin:** built-in classes from a reflected catalog ([#872](https://github.com/oxabl-project/oxabl/issues/872)) ([3e4f393](https://github.com/oxabl-project/oxabl/commit/3e4f393a86942b21abb32f7214dac9b99161c9e8))
* **check:** baseline ratchet, whole-span baseline hashes, SARIF and GitHub output ([#959](https://github.com/oxabl-project/oxabl/issues/959)) ([abaee3d](https://github.com/oxabl-project/oxabl/commit/abaee3d77300e2f35e3e7da149a96c0b29d41d2e))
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
* **style:** a preset key in [workspace.style] ([#856](https://github.com/oxabl-project/oxabl/issues/856)) ([8bcda6e](https://github.com/oxabl-project/oxabl/commit/8bcda6e73c8b5c624ca9e8429b1d2c82d670f221))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))
* **vscode:** go to a transaction, and mark the moment an edit begins one ([#976](https://github.com/oxabl-project/oxabl/issues/976)) ([98b5e71](https://github.com/oxabl-project/oxabl/commit/98b5e7178f1e94422d95e5a161f52e80f3a787ae))
* **vscode:** show the transaction blocks of a file without moving code ([#953](https://github.com/oxabl-project/oxabl/issues/953)) ([bda9f78](https://github.com/oxabl-project/oxabl/commit/bda9f78ca2ae02de7eab803e73bde97671356f0b))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987)) ([853adcf](https://github.com/oxabl-project/oxabl/commit/853adcf1a473e244e4c3c980239d8ea62a8e15e7))


### Bug Fixes

* **debug:** end or keep the AVM as asked, and refresh parameter hints ([#966](https://github.com/oxabl-project/oxabl/issues/966)) ([882af4a](https://github.com/oxabl-project/oxabl/commit/882af4a84113e8be8b67587e3bfdcd41e0f4c604))
* judge class names in headers and operands, and members of WinForms controls ([#963](https://github.com/oxabl-project/oxabl/issues/963)) ([216dd87](https://github.com/oxabl-project/oxabl/commit/216dd878b10a7c2ab4072166e56858543f046a9d))
* **parser:** accept more forms, end a token slice, refuse a misplaced colon ([#950](https://github.com/oxabl-project/oxabl/issues/950)) ([c841bd4](https://github.com/oxabl-project/oxabl/commit/c841bd466f09aa5aa00597b5c1cf39b30475cef0))
* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))
* read nested references, unseen qualifiers and the fields that forms name ([#964](https://github.com/oxabl-project/oxabl/issues/964)) ([b4049e0](https://github.com/oxabl-project/oxabl/commit/b4049e06f5b718dade836bd3814bc8c63c3ca06a))
* **schema:** find every statement that names a table, and read db.table as a record ([#960](https://github.com/oxabl-project/oxabl/issues/960)) ([be1ef9e](https://github.com/oxabl-project/oxabl/commit/be1ef9e3a117288ccfff33769729e49914efc329))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))
* take back the slowdown of the new rules, and compare benchmarks before a merge ([#978](https://github.com/oxabl-project/oxabl/issues/978)) ([d0a88c9](https://github.com/oxabl-project/oxabl/commit/d0a88c9879666405e983a37869e30c407bf1503e))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.6.0 to 0.7.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_handles bumped from 0.5.4 to 0.6.0
    * oxabl_flow bumped from 0.7.4 to 0.8.0
    * oxabl_scope bumped from 0.6.0 to 0.7.0
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_analyze bumped from 9.0.0 to 10.0.0
    * oxabl_apimodel bumped from 0.1.0 to 0.2.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_dotnet bumped from 0.2.0 to 0.3.0
    * oxabl_formatter bumped from 5.0.4 to 6.0.0
    * oxabl_index bumped from 11.0.0 to 12.0.0
    * oxabl_lint bumped from 10.0.0 to 11.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_semantic bumped from 11.0.0 to 12.0.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v8.0.2...oxabl_pipeline-v9.0.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **deps:** move to string_cache 0.11, which keeps pointer provenance ([#941](https://github.com/oxabl-project/oxabl/issues/941))
* **workspace:** read OXABL_DLC_SOURCES at the edge, not inside resolve ([#926](https://github.com/oxabl-project/oxabl/issues/926))
* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.
* **schema:** oxabl check lints the configured .df files under its path and a .df file named on the command line, so a project with such a file can get new findings and a new exit code. The daemon contract goes from 8 to 9.
* **schema:** workspaces that list delta .df files see the folded schema, and SchemaLoader::load_file_alone is replaced by load_file_after.

### Features

* **schema:** .df files as a language, the .df rules and the schema tree from the daemon ([#908](https://github.com/oxabl-project/oxabl/issues/908)) ([40c7494](https://github.com/oxabl-project/oxabl/commit/40c7494f1e9c5b5cbe8070d343e96aac555ac2fd))
* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))
* **schema:** lossless .df tree, schema values and the first schema-aware code rules ([#906](https://github.com/oxabl-project/oxabl/issues/906)) ([0666138](https://github.com/oxabl-project/oxabl/commit/06661380f3dd6434ab72ea0e9ac46f923ac5fdfb))


### Bug Fixes

* **build:** give a compile key to units with macro-made includes, dead-branch includes and odd &IF conditions ([#923](https://github.com/oxabl-project/oxabl/issues/923)) ([fb6b210](https://github.com/oxabl-project/oxabl/commit/fb6b2102420bd9c377bb8b460a04f98fb0018911))
* **deps:** move to string_cache 0.11, which keeps pointer provenance ([#941](https://github.com/oxabl-project/oxabl/issues/941)) ([421b180](https://github.com/oxabl-project/oxabl/commit/421b1802ec24f4f382383e1c612458c7370df945))
* **lint:** the transaction, lock and access rules stay silent on a lost include and an unread base class ([#918](https://github.com/oxabl-project/oxabl/issues/918)) ([c45fe98](https://github.com/oxabl-project/oxabl/commit/c45fe98ff07510c4ec887dd33ef01dc7b749d790))
* **workspace:** read OXABL_DLC_SOURCES at the edge, not inside resolve ([#926](https://github.com/oxabl-project/oxabl/issues/926)) ([c5d8833](https://github.com/oxabl-project/oxabl/commit/c5d8833e012c1d705653db998345f659a3e54354))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.5.3 to 0.6.0
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_parser bumped from 8.0.3 to 9.0.0
    * oxabl_handles bumped from 0.5.3 to 0.5.4
    * oxabl_flow bumped from 0.7.3 to 0.7.4
    * oxabl_scope bumped from 0.5.3 to 0.6.0
    * oxabl_analyze bumped from 8.0.2 to 9.0.0
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_formatter bumped from 5.0.3 to 5.0.4
    * oxabl_index bumped from 10.0.2 to 11.0.0
    * oxabl_lint bumped from 9.0.3 to 10.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0
    * oxabl_semantic bumped from 10.0.2 to 11.0.0
    * oxabl_workspace bumped from 6.1.0 to 7.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0

## [8.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v8.0.1...oxabl_pipeline-v8.0.2) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.5.2 to 0.5.3
    * oxabl_parser bumped from 8.0.2 to 8.0.3
    * oxabl_handles bumped from 0.5.2 to 0.5.3
    * oxabl_flow bumped from 0.7.2 to 0.7.3
    * oxabl_scope bumped from 0.5.2 to 0.5.3
    * oxabl_analyze bumped from 8.0.1 to 8.0.2
    * oxabl_formatter bumped from 5.0.2 to 5.0.3
    * oxabl_index bumped from 10.0.1 to 10.0.2
    * oxabl_lint bumped from 9.0.2 to 9.0.3
    * oxabl_schema bumped from 0.8.2 to 0.8.3
    * oxabl_semantic bumped from 10.0.1 to 10.0.2
    * oxabl_workspace bumped from 6.0.1 to 6.1.0
  * dev-dependencies
    * oxabl_schema bumped from 0.8.2 to 0.8.3

## [8.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v8.0.0...oxabl_pipeline-v8.0.1) (2026-12-06)


### Bug Fixes

* release blockers in format, lint, completion, references and the subtype index ([#882](https://github.com/oxabl-project/oxabl/issues/882)) ([1198e8d](https://github.com/oxabl-project/oxabl/commit/1198e8d799d13a38503c2d6d4108b55e160b00ce))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.5.1 to 0.5.2
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_parser bumped from 8.0.1 to 8.0.2
    * oxabl_handles bumped from 0.5.1 to 0.5.2
    * oxabl_flow bumped from 0.7.1 to 0.7.2
    * oxabl_scope bumped from 0.5.1 to 0.5.2
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_analyze bumped from 8.0.0 to 8.0.1
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_formatter bumped from 5.0.1 to 5.0.2
    * oxabl_index bumped from 10.0.0 to 10.0.1
    * oxabl_lint bumped from 9.0.1 to 9.0.2
    * oxabl_schema bumped from 0.8.1 to 0.8.2
    * oxabl_semantic bumped from 10.0.0 to 10.0.1
    * oxabl_workspace bumped from 6.0.0 to 6.0.1
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_schema bumped from 0.8.1 to 0.8.2

## [8.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v7.0.0...oxabl_pipeline-v8.0.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.5.0 to 0.5.1
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_parser bumped from 8.0.0 to 8.0.1
    * oxabl_handles bumped from 0.5.0 to 0.5.1
    * oxabl_flow bumped from 0.7.0 to 0.7.1
    * oxabl_scope bumped from 0.5.0 to 0.5.1
    * oxabl_analyze bumped from 7.0.0 to 8.0.0
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_dotnet bumped from 0.1.0 to 0.2.0
    * oxabl_formatter bumped from 5.0.0 to 5.0.1
    * oxabl_index bumped from 9.0.0 to 10.0.0
    * oxabl_lint bumped from 9.0.0 to 9.0.1
    * oxabl_schema bumped from 0.8.0 to 0.8.1
    * oxabl_semantic bumped from 9.0.0 to 10.0.0
    * oxabl_workspace bumped from 5.0.0 to 6.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_schema bumped from 0.8.0 to 0.8.1

## [7.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v6.0.0...oxabl_pipeline-v7.0.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708))
* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))
* **lsp:** complete types after AS, NEW and INHERITS with the USING edit ([#678](https://github.com/oxabl-project/oxabl/issues/678)) ([109172e](https://github.com/oxabl-project/oxabl/commit/109172e10b6a683babc6b8bc6a1a8ff2b38465c5))
* **lsp:** fill the arguments of a call chosen from completion ([#621](https://github.com/oxabl-project/oxabl/issues/621)) ([e05a849](https://github.com/oxabl-project/oxabl/commit/e05a84915752a68d79b2a92a46e4dc0edf5fc7fc))
* **lsp:** fill the arguments of method and constructor calls ([#687](https://github.com/oxabl-project/oxabl/issues/687)) ([b456d74](https://github.com/oxabl-project/oxabl/commit/b456d74127980d89402f4a17b0f7ccbc1ab1fec6))
* **lsp:** offer the record phrase options after a WHERE condition ([#680](https://github.com/oxabl-project/oxabl/issues/680)) ([afbfefb](https://github.com/oxabl-project/oxabl/commit/afbfefba2b7c75c125c66577fa25ce896400e6f5))
* **lsp:** rename symbol ([#724](https://github.com/oxabl-project/oxabl/issues/724)) ([2c59298](https://github.com/oxabl-project/oxabl/commit/2c59298e6b879509748f700fd07411c79144b3e5))
* **lsp:** source actions to fix keyword case and expand abbreviations ([#690](https://github.com/oxabl-project/oxabl/issues/690)) ([55e75ca](https://github.com/oxabl-project/oxabl/commit/55e75cadc42fdb34008fc268f4f481a462a5b31d))
* **lsp:** source actions to organize USINGs and strip AppBuilder markup ([#709](https://github.com/oxabl-project/oxabl/issues/709)) ([f8701a4](https://github.com/oxabl-project/oxabl/commit/f8701a4636fc649274ea7e375256be57a2cf77f5))
* **vscode:** add a documentation view with the page at the cursor ([#734](https://github.com/oxabl-project/oxabl/issues/734)) ([e2b6ce2](https://github.com/oxabl-project/oxabl/commit/e2b6ce24ed0100e44dc29ae6f5ae5d077dd82ea2))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708)) ([09c0908](https://github.com/oxabl-project/oxabl/commit/09c090804493e4792acd2066de13173c1aa376db))
* **vscode:** start one language server for each workspace folder ([#646](https://github.com/oxabl-project/oxabl/issues/646)) ([264452c](https://github.com/oxabl-project/oxabl/commit/264452c61ca124bdd8724a5f3787087df3d9be60)), closes [#633](https://github.com/oxabl-project/oxabl/issues/633)
* **wasm:** open a virtual project in the browser engine ([#651](https://github.com/oxabl-project/oxabl/issues/651)) ([d743cdb](https://github.com/oxabl-project/oxabl/commit/d743cdbe5f546e5b3d0a60bff6017023848f6a82))


### Bug Fixes

* **parser:** give the name of an ACCUMULATE its own span ([#722](https://github.com/oxabl-project/oxabl/issues/722)) ([92a102a](https://github.com/oxabl-project/oxabl/commit/92a102adb6d072da45e6d8d065071e61d879fb30))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** make Expression Copy and intern names in a hash table of ids ([#643](https://github.com/oxabl-project/oxabl/issues/643)) ([b89fe4b](https://github.com/oxabl-project/oxabl/commit/b89fe4b0b97dabfac0172448a8c2cc181d700f0e))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **build:** cut dev debuginfo and merge integration test binaries ([#652](https://github.com/oxabl-project/oxabl/issues/652)) ([0842ecd](https://github.com/oxabl-project/oxabl/commit/0842ecdf704d93ca96c196398912e3c1b761a12e))
* **check:** lex and parse an unexpanded root once for the format check and the analysis ([#648](https://github.com/oxabl-project/oxabl/issues/648)) ([d9981f8](https://github.com/oxabl-project/oxabl/commit/d9981f8b7112cac7becd879647466617f37156d6))
* **daemon:** lex and parse a buffer once for each revision ([#650](https://github.com/oxabl-project/oxabl/issues/650)) ([2f77c39](https://github.com/oxabl-project/oxabl/commit/2f77c3978c1edc904aba71fa37814986fa737098))
* fix fresh completion diff, finish [#630](https://github.com/oxabl-project/oxabl/issues/630) parser presizing, cache daemon pass config, and pre-fill NodeIndexVec ([#636](https://github.com/oxabl-project/oxabl/issues/636)) ([1d55278](https://github.com/oxabl-project/oxabl/commit/1d5527853d07ce13440452a3247dd453e71f1f27))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)
* **references:** key the reverse graph and reference searches by file id ([#644](https://github.com/oxabl-project/oxabl/issues/644)) ([edee92a](https://github.com/oxabl-project/oxabl/commit/edee92a034f2ba8ba6b303c64a37e050da95b10b)), closes [#625](https://github.com/oxabl-project/oxabl/issues/625)
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649)) ([ee0bbc3](https://github.com/oxabl-project/oxabl/commit/ee0bbc316e17d84fdf38b45f2b4dfdcace6c0caf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.4.0 to 0.5.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_handles bumped from 0.4.0 to 0.5.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_scope bumped from 0.4.0 to 0.5.0
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_analyze bumped from 6.0.0 to 7.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_formatter bumped from 4.0.0 to 5.0.0
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_lint bumped from 8.0.0 to 9.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0

## [6.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v5.0.0...oxabl_pipeline-v6.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Features

* **lsp:** complete the members of a class after obj: ([#620](https://github.com/oxabl-project/oxabl/issues/620)) ([c5f0f8d](https://github.com/oxabl-project/oxabl/commit/c5f0f8d6b232b74b1b83e1242b1cac310f39b779))
* **lsp:** show a parameter include as one entry in signature help, hints and hover ([#619](https://github.com/oxabl-project/oxabl/issues/619)) ([d278cc6](https://github.com/oxabl-project/oxabl/commit/d278cc6e2aaa0d40943ef7ac562e5e015cee0d70))


### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))
* **completion:** test for the base's own text before a scan of both ends ([#634](https://github.com/oxabl-project/oxabl/issues/634)) ([3e88671](https://github.com/oxabl-project/oxabl/commit/3e886719aefba6bbc389d485bc3c1789d5564579))
* **daemon:** keep the subtype index and build it in the background after the first request ([#622](https://github.com/oxabl-project/oxabl/issues/622)) ([57c62aa](https://github.com/oxabl-project/oxabl/commit/57c62aa199dc7781021a9d279fb60bd9102c182d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.11 to 0.4.0
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
    * oxabl_parser bumped from 6.0.0 to 7.0.0
    * oxabl_handles bumped from 0.3.2 to 0.4.0
    * oxabl_flow bumped from 0.5.2 to 0.6.0
    * oxabl_scope bumped from 0.3.2 to 0.4.0
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_analyze bumped from 5.0.0 to 6.0.0
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_formatter bumped from 3.0.0 to 4.0.0
    * oxabl_index bumped from 7.0.0 to 8.0.0
    * oxabl_lint bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0
    * oxabl_semantic bumped from 7.0.0 to 8.0.0
    * oxabl_style bumped from 0.2.1 to 0.3.0
    * oxabl_workspace bumped from 3.8.0 to 4.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v4.1.0...oxabl_pipeline-v5.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **semantic:** Scope::kind, parent and owner_node are methods, not fields.
* **parser:** a CREATE whose tail does not parse leaves a parse error

### Features

* **lsp:** code completion for keywords, snippets and names in scope ([#534](https://github.com/oxabl-project/oxabl/issues/534)) ([e600394](https://github.com/oxabl-project/oxabl/commit/e6003942dd5ee81663503acc3ed0422689f80348))
* **lsp:** complete records, fields, RUN targets, include files and preprocessor names ([#546](https://github.com/oxabl-project/oxabl/issues/546)) ([6d30754](https://github.com/oxabl-project/oxabl/commit/6d30754e74636091f7c90fc981dd98b5e5b2823c))
* **lsp:** declarations from include files in the outline ([#543](https://github.com/oxabl-project/oxabl/issues/543)) ([6cb14cf](https://github.com/oxabl-project/oxabl/commit/6cb14cfa78751724c799ff61bed2a01579e0e285))
* **lsp:** format a selection ([#540](https://github.com/oxabl-project/oxabl/issues/540)) ([b1cedcb](https://github.com/oxabl-project/oxabl/commit/b1cedcbdcae6a809d11f9918358599e39ea60361))
* **lsp:** go to implementation, super method and type hierarchy ([#531](https://github.com/oxabl-project/oxabl/issues/531)) ([578188c](https://github.com/oxabl-project/oxabl/commit/578188ca8f9ce6c59561500e67bddf0964838b13))
* **lsp:** reference-count code lenses ([#532](https://github.com/oxabl-project/oxabl/issues/532)) ([1af858b](https://github.com/oxabl-project/oxabl/commit/1af858b6fdaa262d205abe24d5e34a24b1491ed9))
* **lsp:** signature help and parameter-name inlay hints ([#533](https://github.com/oxabl-project/oxabl/issues/533)) ([eaeab6b](https://github.com/oxabl-project/oxabl/commit/eaeab6be41c16d152b1b3042b34d4244580d8046))
* **semantic:** type member access and method calls on user classes ([fdf97e3](https://github.com/oxabl-project/oxabl/commit/fdf97e3a89b59c6d3481bd227ecf43557e290f81))


### Bug Fixes

* **effects:** a read of an unknown table makes the summary partial ([#530](https://github.com/oxabl-project/oxabl/issues/530)) ([8a2d523](https://github.com/oxabl-project/oxabl/commit/8a2d52344165c87ef2b8cd428c79ee3bab9b1215))
* **lsp:** an edit no longer waits for a running diagnostics analysis ([#609](https://github.com/oxabl-project/oxabl/issues/609)) ([5a5e83f](https://github.com/oxabl-project/oxabl/commit/5a5e83f26c7f9051de5a62b1e69956fcbad39b24))
* **parser:** a CREATE whose tail does not parse leaves a parse error ([068cfa8](https://github.com/oxabl-project/oxabl/commit/068cfa830a0d911686cca9069d83e85bc678288f))


### Performance Improvements

* **analyze:** fold include findings on plain data ([#583](https://github.com/oxabl-project/oxabl/issues/583)) ([5c9a448](https://github.com/oxabl-project/oxabl/commit/5c9a448c64eb2891795170a9f9752078cbab77b9))
* **check:** find SHARED producers with one expansion and a token scan ([#582](https://github.com/oxabl-project/oxabl/issues/582)) ([c0da43d](https://github.com/oxabl-project/oxabl/commit/c0da43da8f68f284a421fa5e7c9cbb235cf76a2d))
* **check:** index each file once for the run, and design one unit for each text ([#591](https://github.com/oxabl-project/oxabl/issues/591)) ([e0793f4](https://github.com/oxabl-project/oxabl/commit/e0793f470b87704020328d26fe4b495ab27d9cdb))
* **completion:** lex only what a request changes in its base's text ([#610](https://github.com/oxabl-project/oxabl/issues/610)) ([b619d63](https://github.com/oxabl-project/oxabl/commit/b619d638c5ac2c33a552251c3a188cb9d00a4cc3))
* **daemon:** analyse only the changed files in the workspace pass after an edit ([#594](https://github.com/oxabl-project/oxabl/issues/594)) ([cc5ca85](https://github.com/oxabl-project/oxabl/commit/cc5ca85f471f25bc426a56ab5e645b99fe75c5d6))
* **daemon:** cut the fixed cost of a workspace pass ([#611](https://github.com/oxabl-project/oxabl/issues/611)) ([2a3c781](https://github.com/oxabl-project/oxabl/commit/2a3c781abbc06dfad83963a134ae136b53d6e960))
* **lsp:** resolve the reference lenses of a file in one search ([#592](https://github.com/oxabl-project/oxabl/issues/592)) ([91d9306](https://github.com/oxabl-project/oxabl/commit/91d930645dbc1d54ae5e9ec4a3c0eddc194bfc9b))
* **schema:** cache the loaded schema between runs and parse .df words without strings ([#590](https://github.com/oxabl-project/oxabl/issues/590)) ([03b035a](https://github.com/oxabl-project/oxabl/commit/03b035ae384c95a461a33cfacf9017f5bb881d6b))
* **semantic:** find the scope of a statement in a table, and shrink a scope to 48 bytes ([#584](https://github.com/oxabl-project/oxabl/issues/584)) ([258f393](https://github.com/oxabl-project/oxabl/commit/258f393c9f582c77eeb3a4c38defe87a963b2339))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.10 to 0.3.11
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_parser bumped from 5.0.1 to 6.0.0
    * oxabl_handles bumped from 0.3.1 to 0.3.2
    * oxabl_flow bumped from 0.5.1 to 0.5.2
    * oxabl_scope bumped from 0.3.1 to 0.3.2
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_analyze bumped from 4.5.0 to 5.0.0
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_formatter bumped from 2.1.3 to 3.0.0
    * oxabl_index bumped from 6.0.1 to 7.0.0
    * oxabl_lint bumped from 6.0.1 to 7.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2
    * oxabl_semantic bumped from 6.0.1 to 7.0.0
    * oxabl_workspace bumped from 3.7.1 to 3.8.0
  * dev-dependencies
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2

## [4.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v4.0.0...oxabl_pipeline-v4.1.0) (2026-11-25)


### Features

* **lsp:** semantic tokens for the names oxabl resolves ([0e04b4c](https://github.com/oxabl-project/oxabl/commit/0e04b4c154c2811773002c1c2dffe56c86a3151a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.9 to 0.3.10
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
    * oxabl_parser bumped from 5.0.0 to 5.0.1
    * oxabl_handles bumped from 0.3.0 to 0.3.1
    * oxabl_flow bumped from 0.5.0 to 0.5.1
    * oxabl_scope bumped from 0.3.0 to 0.3.1
    * oxabl_analyze bumped from 4.4.0 to 4.5.0
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_formatter bumped from 2.1.2 to 2.1.3
    * oxabl_index bumped from 6.0.0 to 6.0.1
    * oxabl_lint bumped from 6.0.0 to 6.0.1
    * oxabl_schema bumped from 0.6.0 to 0.6.1
    * oxabl_semantic bumped from 6.0.0 to 6.0.1
    * oxabl_workspace bumped from 3.7.0 to 3.7.1
  * dev-dependencies
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_schema bumped from 0.6.0 to 0.6.1

## [4.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.8.0...oxabl_pipeline-v4.0.0) (2026-11-24)


### ⚠ BREAKING CHANGES

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB

### Features

* **cli:** includers of an include finding, check --summary, TX rules bench ([3d32752](https://github.com/oxabl-project/oxabl/commit/3d32752667d399a74b8c5ff855528ebcf3013764))
* **lsp:** dim inactive preprocessor regions ([cc57d5e](https://github.com/oxabl-project/oxabl/commit/cc57d5efd24bbb6b6880abc6276ec0f7460133f6))
* **lsp:** find references and the call hierarchy ([4fbab73](https://github.com/oxabl-project/oxabl/commit/4fbab733b91d8594a30071b5515bdd5b1cf73703))
* **lsp:** folding and selection ranges from the syntax tree ([39ffd97](https://github.com/oxabl-project/oxabl/commit/39ffd97cfc343ee634472870c8d676b42f5200de))
* **lsp:** highlight the other uses of the name under the cursor ([47df7a5](https://github.com/oxabl-project/oxabl/commit/47df7a5a62c4b76358ef6a7c45a4336014561736))
* **lsp:** hover with types, signatures, built-in docs and schema fields ([ca50283](https://github.com/oxabl-project/oxabl/commit/ca502838f6343f5f28a225df5e8b64020b304263))
* **lsp:** inlay hints for locks, index, buffer scope and transactions ([5358467](https://github.com/oxabl-project/oxabl/commit/535846717f49af4de07e31280201cd7f76de8cbd))
* **lsp:** schema browser for the configured .df files ([09e1661](https://github.com/oxabl-project/oxabl/commit/09e166179a76347d56d8e9b173d9e62f8e4865fb))
* **lsp:** show a routine's database effects on hover ([772b5c6](https://github.com/oxabl-project/oxabl/commit/772b5c6943c456e18f080cb1ab7bc6dc89550e62))
* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB ([8e14ef7](https://github.com/oxabl-project/oxabl/commit/8e14ef72ecfac9f8e8d32b62ad5f5aba847158eb))
* **workspace:** detect XCODE-encrypted source and skip it with one message ([a07fa67](https://github.com/oxabl-project/oxabl/commit/a07fa6756fa4dafdd4e408ba36cce8815b90c854))


### Bug Fixes

* **effects:** LIKE temp-tables keep their inherited indexes ([04d70de](https://github.com/oxabl-project/oxabl/commit/04d70de485ec5367caeb3442eae858e21c56783a))
* **lint:** judge HD005 in an include by the roots of the same run ([2291b21](https://github.com/oxabl-project/oxabl/commit/2291b216ba8f57167689a59f8df8449a4ffe07c0))
* **preprocessor:** end an include reference at the first } as the compiler does ([2072df5](https://github.com/oxabl-project/oxabl/commit/2072df58afae02cb78b1861afeeeda065d50ed7a))
* **scope:** the effects of a statement on an inherited buffer or temp-table are attributed ([c27d9e2](https://github.com/oxabl-project/oxabl/commit/c27d9e2c3663a7226f33bbc5ee92398a90f4a3dc))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.8 to 0.3.9
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
    * oxabl_parser bumped from 4.1.1 to 5.0.0
    * oxabl_handles bumped from 0.2.10 to 0.3.0
    * oxabl_flow bumped from 0.4.1 to 0.5.0
    * oxabl_scope bumped from 0.2.10 to 0.3.0
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_analyze bumped from 4.3.0 to 4.4.0
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_formatter bumped from 2.1.1 to 2.1.2
    * oxabl_index bumped from 5.3.0 to 6.0.0
    * oxabl_lint bumped from 5.1.1 to 6.0.0
    * oxabl_schema bumped from 0.5.0 to 0.6.0
    * oxabl_semantic bumped from 5.2.0 to 6.0.0
    * oxabl_workspace bumped from 3.6.2 to 3.7.0
  * dev-dependencies
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_schema bumped from 0.5.0 to 0.6.0

## [3.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.7.0...oxabl_pipeline-v3.8.0) (2026-11-23)


### Features

* **lsp:** go to definition and document links ([9a89c3d](https://github.com/oxabl-project/oxabl/commit/9a89c3d344cee9ac558d7a9218565496066da4d0))
* **lsp:** go to definition and document links ([1df981d](https://github.com/oxabl-project/oxabl/commit/1df981dfba85c1ffadd26219b36e402a881ef6ca)), closes [#407](https://github.com/oxabl-project/oxabl/issues/407) [#408](https://github.com/oxabl-project/oxabl/issues/408)
* **navigation:** go to procedures run in a persistent handle ([c401218](https://github.com/oxabl-project/oxabl/commit/c401218d08daa6576d9fbb3b2d31197b1ad8d20f))
* **navigation:** go to procedures run in a persistent handle ([44a774f](https://github.com/oxabl-project/oxabl/commit/44a774f24e062bab53a27e660b14bbe4a24cc83b))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.7 to 0.3.8
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
    * oxabl_parser bumped from 4.1.0 to 4.1.1
    * oxabl_flow bumped from 0.4.0 to 0.4.1
    * oxabl_scope bumped from 0.2.9 to 0.2.10
    * oxabl_analyze bumped from 4.2.2 to 4.3.0
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_formatter bumped from 2.1.0 to 2.1.1
    * oxabl_index bumped from 5.2.1 to 5.3.0
    * oxabl_lint bumped from 5.1.0 to 5.1.1
    * oxabl_schema bumped from 0.4.7 to 0.5.0
    * oxabl_semantic bumped from 5.1.0 to 5.2.0
    * oxabl_workspace bumped from 3.6.1 to 3.6.2
  * dev-dependencies
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_schema bumped from 0.4.7 to 0.5.0

## [3.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.6.1...oxabl_pipeline-v3.7.0) (2026-11-20)


### Features

* ABL document outline, and no-setup defaults for the editor ([375b8c4](https://github.com/oxabl-project/oxabl/commit/375b8c4704d4de20e8104c188fb0b9b7d6f2f855))
* **lsp:** without an oxabl.toml, no diagnostics and no formatting ([c120ed7](https://github.com/oxabl-project/oxabl/commit/c120ed7697a8b5df89fc9d106315380ae7a0c5f7))


### Bug Fixes

* **parser:** stop at a nesting and chain limit, and parse on a stack of known size ([7b741da](https://github.com/oxabl-project/oxabl/commit/7b741dae5637ba90408c8ac0a857464a5c44ee13))
* **pipeline:** a signed ENUM value belongs to its member ([83e61c6](https://github.com/oxabl-project/oxabl/commit/83e61c61b6fe20e258a0cd704e66a64c0d01f8eb))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.6 to 0.3.7
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
    * oxabl_parser bumped from 4.0.5 to 4.1.0
    * oxabl_flow bumped from 0.3.8 to 0.4.0
    * oxabl_scope bumped from 0.2.8 to 0.2.9
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_analyze bumped from 4.2.1 to 4.2.2
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_formatter bumped from 2.0.8 to 2.1.0
    * oxabl_index bumped from 5.2.0 to 5.2.1
    * oxabl_lint bumped from 5.0.5 to 5.1.0
    * oxabl_schema bumped from 0.4.6 to 0.4.7
    * oxabl_semantic bumped from 5.0.5 to 5.1.0
    * oxabl_workspace bumped from 3.6.0 to 3.6.1
  * dev-dependencies
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_schema bumped from 0.4.6 to 0.4.7

## [3.6.1](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.6.0...oxabl_pipeline-v3.6.1) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.5 to 0.3.6
    * oxabl_parser bumped from 4.0.4 to 4.0.5
    * oxabl_flow bumped from 0.3.7 to 0.3.8
    * oxabl_scope bumped from 0.2.7 to 0.2.8
    * oxabl_analyze bumped from 4.2.0 to 4.2.1
    * oxabl_formatter bumped from 2.0.7 to 2.0.8
    * oxabl_index bumped from 5.1.0 to 5.2.0
    * oxabl_lint bumped from 5.0.4 to 5.0.5
    * oxabl_schema bumped from 0.4.5 to 0.4.6
    * oxabl_semantic bumped from 5.0.4 to 5.0.5
    * oxabl_workspace bumped from 3.5.0 to 3.6.0
  * dev-dependencies
    * oxabl_schema bumped from 0.4.5 to 0.4.6

## [3.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.5.0...oxabl_pipeline-v3.6.0) (2026-11-17)


### Features

* **build:** key units that use classes under per-directory PROPATHs ([f17685f](https://github.com/oxabl-project/oxabl/commit/f17685fb429585f7d7182b3cf5b65eb7f9b206b5))


### Bug Fixes

* **pipeline:** a name written as x:member in a skipped branch is a variable when one comes before it ([62d447a](https://github.com/oxabl-project/oxabl/commit/62d447a57952e7f302c0f051667f06905ce27c36))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 4.1.0 to 4.2.0

## [3.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.4.2...oxabl_pipeline-v3.5.0) (2026-11-16)


### Features

* **build:** report how each class name resolves under per-directory PROPATHs ([3d96f1c](https://github.com/oxabl-project/oxabl/commit/3d96f1c262f17978a2273cf7f76f98bdd334b0a7))
* **build:** report how each class name resolves under per-directory PROPATHs ([171d2b0](https://github.com/oxabl-project/oxabl/commit/171d2b065ce539494abb252c78aac250a90c3b72))


### Bug Fixes

* **build:** resolve includes of a class from its package root, as the compiler does ([954ce9c](https://github.com/oxabl-project/oxabl/commit/954ce9c1fb6d893eae9859fa15eb5f4663d9667d))
* **build:** resolve includes of a class from its package root, as the compiler does ([c95549f](https://github.com/oxabl-project/oxabl/commit/c95549f2a5e5418bc69585fcae56c02b07a3ec8d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.4 to 0.3.5
    * oxabl_parser bumped from 4.0.3 to 4.0.4
    * oxabl_flow bumped from 0.3.6 to 0.3.7
    * oxabl_scope bumped from 0.2.6 to 0.2.7
    * oxabl_analyze bumped from 4.0.4 to 4.1.0
    * oxabl_formatter bumped from 2.0.6 to 2.0.7
    * oxabl_index bumped from 5.0.3 to 5.1.0
    * oxabl_lint bumped from 5.0.3 to 5.0.4
    * oxabl_semantic bumped from 5.0.3 to 5.0.4

## [3.4.2](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.4.1...oxabl_pipeline-v3.4.2) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.3 to 0.3.4
    * oxabl_parser bumped from 4.0.2 to 4.0.3
    * oxabl_flow bumped from 0.3.5 to 0.3.6
    * oxabl_scope bumped from 0.2.5 to 0.2.6
    * oxabl_analyze bumped from 4.0.3 to 4.0.4
    * oxabl_formatter bumped from 2.0.5 to 2.0.6
    * oxabl_index bumped from 5.0.2 to 5.0.3
    * oxabl_lint bumped from 5.0.2 to 5.0.3
    * oxabl_schema bumped from 0.4.4 to 0.4.5
    * oxabl_semantic bumped from 5.0.2 to 5.0.3
    * oxabl_workspace bumped from 3.4.0 to 3.5.0
  * dev-dependencies
    * oxabl_schema bumped from 0.4.4 to 0.4.5

## [3.4.1](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.4.0...oxabl_pipeline-v3.4.1) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.2 to 0.3.3
    * oxabl_parser bumped from 4.0.1 to 4.0.2
    * oxabl_flow bumped from 0.3.4 to 0.3.5
    * oxabl_scope bumped from 0.2.4 to 0.2.5
    * oxabl_analyze bumped from 4.0.2 to 4.0.3
    * oxabl_formatter bumped from 2.0.4 to 2.0.5
    * oxabl_index bumped from 5.0.1 to 5.0.2
    * oxabl_lint bumped from 5.0.1 to 5.0.2
    * oxabl_semantic bumped from 5.0.1 to 5.0.2

## [3.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.3.1...oxabl_pipeline-v3.4.0) (2026-11-11)


### Features

* **config:** turn diagnostics and formatting on or off in [workspace.features] ([5f9d715](https://github.com/oxabl-project/oxabl/commit/5f9d715a394471319298f6895077ba9179d408c1))
* **config:** turn diagnostics and formatting on or off in [workspace.features] ([55e57ec](https://github.com/oxabl-project/oxabl/commit/55e57ecef9141909908b7416593d21b983f70932))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.1 to 0.3.2
    * oxabl_parser bumped from 4.0.0 to 4.0.1
    * oxabl_flow bumped from 0.3.3 to 0.3.4
    * oxabl_scope bumped from 0.2.3 to 0.2.4
    * oxabl_analyze bumped from 4.0.1 to 4.0.2
    * oxabl_formatter bumped from 2.0.3 to 2.0.4
    * oxabl_index bumped from 5.0.0 to 5.0.1
    * oxabl_lint bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.4.3 to 0.4.4
    * oxabl_semantic bumped from 5.0.0 to 5.0.1
    * oxabl_workspace bumped from 3.3.0 to 3.4.0
  * dev-dependencies
    * oxabl_schema bumped from 0.4.3 to 0.4.4

## [3.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.3.0...oxabl_pipeline-v3.3.1) (2026-11-10)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.3.0 to 0.3.1
    * oxabl_analyze bumped from 4.0.0 to 4.0.1
    * oxabl_index bumped from 4.0.0 to 5.0.0
    * oxabl_lint bumped from 4.0.0 to 5.0.0
    * oxabl_semantic bumped from 4.0.0 to 5.0.0

## [3.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.2.0...oxabl_pipeline-v3.3.0) (2026-11-06)


### Features

* **build:** graph store, incremental refresh and oxabl build --plan ([50d3004](https://github.com/oxabl-project/oxabl/commit/50d3004216da610003c27a3a1430bdb97fdfcbe3))
* **pipeline:** add LintPipeline::edges_of_observed ([4ebf2b1](https://github.com/oxabl-project/oxabl/commit/4ebf2b1f6e3f078cb51d85de9bdf3691eef0c80e))
* **pipeline:** observed analysis for the build tool's refresh ([af09fc0](https://github.com/oxabl-project/oxabl/commit/af09fc059328ea814d51b0a481e1cc2f7e64f65f))
* **workspace:** add the [build] tables, [workspace.sources].dlc and $DLC include path entries ([4dae3e6](https://github.com/oxabl-project/oxabl/commit/4dae3e69e8308fb3a2ccaf2982cc2f7339a5b62e))


### Performance Improvements

* **pipeline:** build TX004's workspace summaries on all cores ([75d9f8e](https://github.com/oxabl-project/oxabl/commit/75d9f8e1bc29a50364db54900c7161e53680dcb6))
* **pipeline:** build TX004's workspace summaries on all cores ([f289387](https://github.com/oxabl-project/oxabl/commit/f289387b593c36806a16f7c546e96b2237e974aa))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.2.2 to 0.3.0
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_parser bumped from 3.0.2 to 4.0.0
    * oxabl_flow bumped from 0.3.2 to 0.3.3
    * oxabl_scope bumped from 0.2.2 to 0.2.3
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_analyze bumped from 3.0.2 to 4.0.0
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_formatter bumped from 2.0.2 to 2.0.3
    * oxabl_index bumped from 3.1.0 to 4.0.0
    * oxabl_lint bumped from 3.0.2 to 4.0.0
    * oxabl_schema bumped from 0.4.2 to 0.4.3
    * oxabl_semantic bumped from 3.0.2 to 4.0.0
    * oxabl_style bumped from 0.2.0 to 0.2.1
    * oxabl_workspace bumped from 3.2.0 to 3.3.0
  * dev-dependencies
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_schema bumped from 0.4.2 to 0.4.3

## [3.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.1.0...oxabl_pipeline-v3.2.0) (2026-10-20)


### Features

* **index:** let a client cap the threads the known-file scans use ([950eae5](https://github.com/oxabl-project/oxabl/commit/950eae56a6af3b43288c2e66efefbe41ba219def))


### Performance Improvements

* **index:** scan known files outside the memo lock, and CachedFileSystem fixes ([e506994](https://github.com/oxabl-project/oxabl/commit/e506994ce48ac4f6dc98644cf9046ebb27d3e439))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.2.1 to 0.2.2
    * oxabl_parser bumped from 3.0.1 to 3.0.2
    * oxabl_flow bumped from 0.3.1 to 0.3.2
    * oxabl_scope bumped from 0.2.1 to 0.2.2
    * oxabl_analyze bumped from 3.0.1 to 3.0.2
    * oxabl_formatter bumped from 2.0.1 to 2.0.2
    * oxabl_index bumped from 3.0.1 to 3.1.0
    * oxabl_lint bumped from 3.0.1 to 3.0.2
    * oxabl_schema bumped from 0.4.1 to 0.4.2
    * oxabl_semantic bumped from 3.0.1 to 3.0.2
    * oxabl_workspace bumped from 3.1.0 to 3.2.0
  * dev-dependencies
    * oxabl_schema bumped from 0.4.1 to 0.4.2

## [3.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v3.0.0...oxabl_pipeline-v3.1.0) (2026-10-20)


### Features

* **pipeline:** add SharedRun, one index and one conditional include cache for a walk's threads ([590c481](https://github.com/oxabl-project/oxabl/commit/590c4811df62c8cf46bc44198ba22045b7daff1e))


### Bug Fixes

* **pipeline:** keep the closure cache's index view free of lookups the uncached analysis does not make ([3c2c402](https://github.com/oxabl-project/oxabl/commit/3c2c4023e32150a4bbb05a74076fb6bae708b64b))
* **workspace:** let CachedFileSystem wrap an unsized filesystem instead of adding blanket impls ([a07d79b](https://github.com/oxabl-project/oxabl/commit/a07d79becfa5d1a2fc79e5dfc1ae8493ff443ca0))


### Performance Improvements

* **pipeline:** expand each conditional include target once per SharedRun ([97ab6e2](https://github.com/oxabl-project/oxabl/commit/97ab6e24ad000dbc5c9f6f2e987c73b2e9bc89ad))
* **pipeline:** share one index and include cache across a workspace walk's threads ([0776695](https://github.com/oxabl-project/oxabl/commit/0776695113f8869a459cf595a9ef000edc660711))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.2.0 to 0.2.1
    * oxabl_parser bumped from 3.0.0 to 3.0.1
    * oxabl_flow bumped from 0.3.0 to 0.3.1
    * oxabl_scope bumped from 0.2.0 to 0.2.1
    * oxabl_analyze bumped from 3.0.0 to 3.0.1
    * oxabl_formatter bumped from 2.0.0 to 2.0.1
    * oxabl_index bumped from 3.0.0 to 3.0.1
    * oxabl_lint bumped from 3.0.0 to 3.0.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1
    * oxabl_semantic bumped from 3.0.0 to 3.0.1
    * oxabl_workspace bumped from 3.0.0 to 3.1.0
  * dev-dependencies
    * oxabl_schema bumped from 0.4.0 to 0.4.1

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v2.0.0...oxabl_pipeline-v3.0.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **analysis:** oxabl_lint::RunShared now has a lifetime parameter so it can borrow a callee summary provider. Types that store RunShared must supply that lifetime.
* **parser:** StatementKind has new Export and Import variants; EXPORT and IMPORT no longer parse to Skipped.
* **workspace:** `SourcesConfig` gains the public fields `encoding` and `fallback_encoding`, and `PipelineConfig` gains the public field `decoding`. Code that builds either with a struct literal must set them.
* **daemon:** `ReverseGraph::build_with` takes the file list, a job count, a factory for per-worker run handles and an `Fn` inspect that returns a value, and returns the graph together with the inspected values. `ReverseGraph` now derives `Debug` and `PartialEq`.
* **pipeline:** `ConditionalIncludeClosure` has a new `references` field and is now `#[non_exhaustive]`.
* **workspace:** `SourcesConfig` has a new pub field, `root_relative_include_paths`; `PipelineConfig` has a new pub field, `root_relative_include_paths`; `IncludeContext` has a new pub field, `root_relative_paths`.
* **pipeline:** `PreprocessedFile` has a new pub field, `skipped_text`. `MAX_INCLUDE_DEPTH` is now public.
* **parser:** StatementKind has a new Put variant; PUT no longer parses to Skipped.
* **pipeline:** CollectedDiagnostics has a new public field, include_origin, so code that builds it with a struct expression must set it.
* **workspace:** SourcesConfig and PipelineConfig gain a pub root_extensions field.
* **index:** index_file takes an IncludeContext instead of a PreprocessorConfig. SharedProducers::build and definitions_in take an IncludeContext instead of a filesystem and a PreprocessorConfig. IndexHandle::set_preprocessor is replaced by set_environment, which takes the PipelineConfig, and IndexEnvironment gains an include_paths field.
* **pipeline:** the edge_set_with callback receives a LintResult without lint findings or type-check diagnostics; edge_set runs no lint rules.
* **index:** SourcesConfig and PipelineConfig gain a pub case_insensitive_lookup field.
* **analyze:** `oxabl_analyze::IncludeFinding` and `oxabl_analyze::CollectedDiagnostics` are `#[non_exhaustive]`. Code outside the crate can no longer build them with a struct expression or match them without `..`. Use `CollectedDiagnostics::new`; `IncludeFinding` is produced by the crate only.
* **lint:** `oxabl_analyze::CollectedDiagnostics` has a new public field, `include_findings`. Code that builds it with a struct literal must set it or use `..Default::default()`.
* **preprocessor:** `PreprocessedFile` has a new pub field, `skipped_includes`.
* **parser:** `StatementKind::Do`, `Repeat` and `ForEach` have a new

### Features

* **analysis:** add callee summaries and database explanations ([ac6fd5d](https://github.com/oxabl-project/oxabl/commit/ac6fd5d57965e713c8df46086e5c9d5419427682))
* **effects:** strict ABL M4: call graph, database effects, callee summaries, DB001 and explain ([f68126d](https://github.com/oxabl-project/oxabl/commit/f68126d6b8d4f7718558a542abfdc90a43b7cf7e))
* **index:** add opt-in case-insensitive class and program lookup ([6b14dc8](https://github.com/oxabl-project/oxabl/commit/6b14dc808ed1118c3634eee3a59cd47f6f44afe9)), closes [#214](https://github.com/oxabl-project/oxabl/issues/214)
* **index:** index classes built from includes through the preprocessor ([1d80f13](https://github.com/oxabl-project/oxabl/commit/1d80f13fed347e40f75eb88940f54db79bcbec1d)), closes [#225](https://github.com/oxabl-project/oxabl/issues/225)
* **lint:** add the strict.locks rules LK001-LK003 ([318f55f](https://github.com/oxabl-project/oxabl/commit/318f55fd9a7367bf78a6475fb75056bc494abc2f))
* **lsp:** code lens for database effect summaries ([530aa7b](https://github.com/oxabl-project/oxabl/commit/530aa7b1cd76e46d4b25e3e4db6082f299bd99ec))
* **lsp:** show cached database effect summaries as code lenses ([2924b89](https://github.com/oxabl-project/oxabl/commit/2924b89d1fffc950307c8b3453fce42c8ee7c80c))
* **parser:** head-parse EXPORT and IMPORT ([59f6c2c](https://github.com/oxabl-project/oxabl/commit/59f6c2c074d9d2a0f2f2038e60d171e48532f1e3)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse PUT and trim the harvest of OS-* file statements ([ba9faee](https://github.com/oxabl-project/oxabl/commit/ba9faeef75aa39f3b549c9c13b7ae2b2580f2801)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **pipeline:** list class and program names in not-taken &IF branches and the closure of conditional includes ([6b153d6](https://github.com/oxabl-project/oxabl/commit/6b153d631c4c6e4750fa13cc740f14cc9dd203ed))
* **pipeline:** list the class and program names a conditional include's target writes ([81462eb](https://github.com/oxabl-project/oxabl/commit/81462eb81a826051c2e285bf6f0d855f5dbd316c))
* **pipeline:** retain include-origin findings with their compilation context ([950e08b](https://github.com/oxabl-project/oxabl/commit/950e08bc61f631828eb57261cc26f00a9b2f166f))
* **preprocessor:** carry include references in not-taken &IF branches ([b1057ac](https://github.com/oxabl-project/oxabl/commit/b1057ac88120afad1ce4d59acb2deb808a3fcc9e))
* **scope:** strict-analysis M3: oxabl_scope, the LISTING harness, LK001-LK003 and TX001-TX005 ([d4779c9](https://github.com/oxabl-project/oxabl/commit/d4779c9f0ff420c55403a67b93c773dd24a4c6dd))
* **workspace:** make the root extension set configurable ([8994bb4](https://github.com/oxabl-project/oxabl/commit/8994bb4b21dc869b3c05be77310dd8324049b7e8)), closes [#143](https://github.com/oxabl-project/oxabl/issues/143)
* **workspace:** read source files in a configured encoding ([68164e3](https://github.com/oxabl-project/oxabl/commit/68164e3e46912235b76836838879080fc17f0869))
* **workspace:** search each root's own directory first with root_relative_include_paths ([1793dc7](https://github.com/oxabl-project/oxabl/commit/1793dc7d65eaba696cf115172a04422b2f5b061a))


### Bug Fixes

* **analyze:** mark IncludeFinding and CollectedDiagnostics non-exhaustive ([40a0bae](https://github.com/oxabl-project/oxabl/commit/40a0bae77f1a1c6a6cd4a0886522d719b0076b7a))
* **index:** answer SHARED producers independently of earlier files ([cee66f4](https://github.com/oxabl-project/oxabl/commit/cee66f4021eba6c82e1e40fea206a676cb7bb8f9)), closes [#224](https://github.com/oxabl-project/oxabl/issues/224)
* **index:** give a SHARED producer the same answer in every seeding mode ([d6bb24f](https://github.com/oxabl-project/oxabl/commit/d6bb24f5efb4ee08b583530b2d66834a17a5f3f6))
* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **lint:** report handle findings anchored in an include at the use site ([b414a76](https://github.com/oxabl-project/oxabl/commit/b414a76e4179e87c6b78a06d8fa732b883a631af))
* **parser:** keep the expression of a block header ON phrase action ([c930ea0](https://github.com/oxabl-project/oxabl/commit/c930ea016dcb12e644b3df2a34ed3baf7154f6f0)), closes [#226](https://github.com/oxabl-project/oxabl/issues/226)
* **semantic:** an unqualified name under an unread superclass is unknowable ([07b4825](https://github.com/oxabl-project/oxabl/commit/07b4825df5c4b3e037d2912aade44fc8df5ed582)), closes [#178](https://github.com/oxabl-project/oxabl/issues/178)
* **semantic:** give record-only schema table references an edge ([3f8e090](https://github.com/oxabl-project/oxabl/commit/3f8e090ec4bd58fd724f4e2fb334a693207f401f)), closes [#223](https://github.com/oxabl-project/oxabl/issues/223)
* **semantic:** look up the class-shaped runs of a modelled statement's skipped tail ([0da4553](https://github.com/oxabl-project/oxabl/commit/0da45535c733292776ca1baf659831c4af962cd0))
* sweep of 25 open parser, semantic, lint and schema issues ([f01fcce](https://github.com/oxabl-project/oxabl/commit/f01fcce408f13c4c20050f712a683435b57a4a46))


### Performance Improvements

* **check:** scan the SHARED producer map on every core ([fa951a2](https://github.com/oxabl-project/oxabl/commit/fa951a247a9754d992970c543437ba5d0d159b7d))
* **daemon:** build the cold workspace pass on every core ([4efe428](https://github.com/oxabl-project/oxabl/commit/4efe428e7774965b106413dc90cf48a6ebc0dd9c)), closes [#170](https://github.com/oxabl-project/oxabl/issues/170)
* **pipeline:** build edge sets without lint rules or type checks ([bcf44d3](https://github.com/oxabl-project/oxabl/commit/bcf44d36ba12efa7fed1558bac1bb1bf4ddc3733)), closes [#218](https://github.com/oxabl-project/oxabl/issues/218)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_effects bumped from 0.1.0 to 0.2.0
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
    * oxabl_parser bumped from 2.0.0 to 3.0.0
    * oxabl_flow bumped from 0.2.0 to 0.3.0
    * oxabl_scope bumped from 0.1.0 to 0.2.0
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_analyze bumped from 2.0.0 to 3.0.0
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_formatter bumped from 1.0.3 to 2.0.0
    * oxabl_index bumped from 2.0.0 to 3.0.0
    * oxabl_lint bumped from 2.0.0 to 3.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
    * oxabl_semantic bumped from 2.0.0 to 3.0.0
    * oxabl_workspace bumped from 2.0.0 to 3.0.0
  * dev-dependencies
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_schema bumped from 0.3.1 to 0.4.0

## [2.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v1.2.1...oxabl_pipeline-v2.0.0) (2026-10-14)


### ⚠ BREAKING CHANGES

* **semantic:** oxabl_semantic::ClassDescriptor (re-exported by oxabl) has a new public field, imports, so struct literals need it. A new public type, ImportContext, is exported from both crates.
* **index:** oxabl_index::DegradedReason, oxabl_index::Completeness and oxabl_preprocessor::TextLossKind are #[non_exhaustive]; an exhaustive match on any of them outside its crate no longer compiles.
* **index:** oxabl_index::EdgeInputs has a new field include_origins, and oxabl_analyze::ExpandedFile::unresolved_includes and unreadable_includes now also hold references reached only through the root's own {&var} substitutions, with the substitution as their site.
* **index:** oxabl_index::index_file takes a third argument, &PreprocessorConfig.
* **index:** EdgeInputs gains preprocessor_loss, UnresolvedIncludeInput gains unterminated, UnreadableIncludeInput gains include_site, and nested_unresolved_includes takes NestedUnresolvedIncludeInput. DegradedReason gains two variants.
* **workspace:** PipelineConfig gains the public run_extensions field.
* **index:** ClassKind gains the Enum variant.
* **preprocessor:** PipelineConfig gains the public preprocessor field.
* **index:** DependencyEdge, UnresolvedReference and EdgeInputs gain an include_site field; the analyze envelope's dependency rows gain include_site (dependencies section version 4).
* **index:** EdgeInputs gains fields for nested unresolved includes, unreadable includes and parse recovery; DependencyEdges carries a completeness signal.

### Features

* **cli:** check context-free strict rules in the include files of a walked tree ([7b931f0](https://github.com/oxabl-project/oxabl/commit/7b931f0770f0149ff22c6f0c35658085682797c5))
* **index:** degrade the edge set on preprocessor loss and unmodelled statements ([5fd8261](https://github.com/oxabl-project/oxabl/commit/5fd8261475d3fa49af2d356ee3cbc69ce18ceec6))
* **index:** give every dependency edge an include-site origin ([89c08ac](https://github.com/oxabl-project/oxabl/commit/89c08ac453605a2d085d8dd3873675c90a8386a9)), closes [#208](https://github.com/oxabl-project/oxabl/issues/208)
* **index:** mark the degradation and text-loss enums non-exhaustive ([6999df2](https://github.com/oxabl-project/oxabl/commit/6999df2dc5410ed79b6d92da6240c0d07e08f449))
* **index:** report every silent dependency outcome and a completeness signal ([ca77b1f](https://github.com/oxabl-project/oxabl/commit/ca77b1f84ad2a813716c1384bb34bc0a58c9d973))
* **lint:** register CL001, CL002, CL005 and TX006 in their strict groups ([714834e](https://github.com/oxabl-project/oxabl/commit/714834e13ebb313b70c94ca7dc1438215304e3c4))
* **pipeline:** apply lint overrides per file and warn on unknown names ([e65a26e](https://github.com/oxabl-project/oxabl/commit/e65a26e0e9e68a64895dfe032639c77cbb40f281))
* **pipeline:** name the connected databases after the schema files ([57841d4](https://github.com/oxabl-project/oxabl/commit/57841d4ec9e6ec978d63299fc28884d9e0ef1ed8))
* **preprocessor:** answer the AVM's predefined names ([d996c49](https://github.com/oxabl-project/oxabl/commit/d996c49d821b7e086a4e0dfb691962e3f4c6bd8f)), closes [#216](https://github.com/oxabl-project/oxabl/issues/216)
* **workspace:** configure the extension order for an extensionless RUN ([77c1e5f](https://github.com/oxabl-project/oxabl/commit/77c1e5fdf2dfee4b9264122c8f838310a2af0bc1))


### Bug Fixes

* **index:** apply the configured predefined names to a file's own directives ([c925a40](https://github.com/oxabl-project/oxabl/commit/c925a40fb7ce99b4b309dd31ac69e13568704c0b))
* **index:** index ENUM declarations and in-file directive-built classes ([feb5ad0](https://github.com/oxabl-project/oxabl/commit/feb5ad055d32985787649b56a8eed0fd1142fd97))
* **index:** look for an include ahead of the class header statement ([b3a8053](https://github.com/oxabl-project/oxabl/commit/b3a8053378bb531e505b5d6d80d863eda4f84c2d))
* **index:** probe every spelling of a run extension and normalize hand-built lists ([94ec29a](https://github.com/oxabl-project/oxabl/commit/94ec29a841e850330176b05130b55b5e14c3d045))
* **index:** treat an include named through the root's own define as a direct include ([52f7734](https://github.com/oxabl-project/oxabl/commit/52f7734b971871884d32e2410e34ed9efa38c176))
* **lint:** lower only the findings an includer can change ([4e29dbc](https://github.com/oxabl-project/oxabl/commit/4e29dbc0cf283ae44d61891eb1b44173b0ca53de))
* **lint:** lower the confidence of includer-dependent fragment findings ([4fcec91](https://github.com/oxabl-project/oxabl/commit/4fcec91f4528a01993297ec2456a7555bd969046))
* **lint:** make block-var-used-outside path-aware ([4bc6785](https://github.com/oxabl-project/oxabl/commit/4bc67857b18afb558a3e19d5fe9b09c0f774076a)), closes [#124](https://github.com/oxabl-project/oxabl/issues/124) [#126](https://github.com/oxabl-project/oxabl/issues/126)
* **lint:** rank group toggles below rule settings and warn on an override with no files ([e31d5f8](https://github.com/oxabl-project/oxabl/commit/e31d5f8295aebeb94fbaff09a1106f185b38ed73))
* **parser:** keep the expressions that carry class and program edges ([cf051a0](https://github.com/oxabl-project/oxabl/commit/cf051a05a9fbc4dd8aa380cefd9691f56ac5ac09))
* **parser:** stop an unclosed generic bracket at the statement end ([0b2d4c0](https://github.com/oxabl-project/oxabl/commit/0b2d4c05e1817bf04b68ddd776c1baf0d474bbb6))
* **pipeline:** keep the stem match for an unresolved row when the stem is shared ([4f58a88](https://github.com/oxabl-project/oxabl/commit/4f58a8857b2bdcf0f5a8c60c691fd46dffe9181e))
* **pipeline:** rebuild the files whose unresolved rows name the subject ([be5ba49](https://github.com/oxabl-project/oxabl/commit/be5ba49c27ca01cd68a81c9712ecacadf277b3f5))
* **preprocessor:** close the last silent branch choices in &IF evaluation ([5d9fc53](https://github.com/oxabl-project/oxabl/commit/5d9fc53be1ad38b960e3dbf06a070a4843cc154e))
* **preprocessor:** evaluate DBTYPE, CONNECTED and LDBNAME from the listed databases ([223560c](https://github.com/oxabl-project/oxabl/commit/223560c095e31cf45d2a44db8012a74e9fda1dfa))
* **preprocessor:** evaluate the functions an &IF names, or say it guessed ([026e29e](https://github.com/oxabl-project/oxabl/commit/026e29e4fc9fff19a17ace4b872f2210d15129da))
* **preprocessor:** expand include references with whitespace inside the braces ([82f05de](https://github.com/oxabl-project/oxabl/commit/82f05dee1506581e02016358d2a747b7a6563f90)), closes [#209](https://github.com/oxabl-project/oxabl/issues/209)
* **preprocessor:** read a define comment that spans lines to its close ([fb52456](https://github.com/oxabl-project/oxabl/commit/fb52456764aae62ee347732efc588e04f1a71653))
* **preprocessor:** settle an AND or OR chain by its result, not by operand order ([a8e20d0](https://github.com/oxabl-project/oxabl/commit/a8e20d0b66a94fade1c08c913d4727fff6093f34))
* **preprocessor:** treat a database list inferred from schema files as partial ([c26de87](https://github.com/oxabl-project/oxabl/commit/c26de8751a8a8af649c800503e79f9c8e8eb7da1))
* **semantic:** do not record RUN through a handle as a program reference ([3abc7f0](https://github.com/oxabl-project/oxabl/commit/3abc7f0769981d293042d4babc0c81e7785ee9fa)), closes [#215](https://github.com/oxabl-project/oxabl/issues/215)
* **semantic:** keep missing-class rows under shipped parents and in widget statements ([e00a6d0](https://github.com/oxabl-project/oxabl/commit/e00a6d0ca6cb067fb6daa91509c6ef576ecbce5d))
* **semantic:** leave no row for a bare RUN name that no file supplies ([4aa0ab0](https://github.com/oxabl-project/oxabl/commit/4aa0ab005e7652db0bf15362d51a86cb9fcd52a1))
* **semantic:** let an explicit USING decide whether a missed class is shipped ([7241c73](https://github.com/oxabl-project/oxabl/commit/7241c7301e60c5f927722a7a6daff192206a90fd))
* **semantic:** let an unseen import outrank a shipped wildcard in a parent's header ([2996a8d](https://github.com/oxabl-project/oxabl/commit/2996a8d66c264aacd2bf36c2570cda0d8f5d1433))
* **semantic:** merge the lookups of two spellings of one class ([b949dab](https://github.com/oxabl-project/oxabl/commit/b949dabf0665b8c8d6dfbc1d5084713d0cd0c60f))
* **semantic:** read a parent's supertypes through the declaring file's imports ([fcfc554](https://github.com/oxabl-project/oxabl/commit/fcfc55497b368819c74d5d2d8454010f083d9892))
* **semantic:** record the parameter types of a function prototype as class sites ([fc78d4c](https://github.com/oxabl-project/oxabl/commit/fc78d4cfe7b1d3b71e0a523c093412b9069b7e3f))
* **semantic:** record the type arguments of a generic class as class sites ([1b854fc](https://github.com/oxabl-project/oxabl/commit/1b854fccc8aaf532ef379f61b6fb3a41975153d6))
* **semantic:** report an unusable class at a naming site as an edge and a row ([658f2b2](https://github.com/oxabl-project/oxabl/commit/658f2b23429d1ab6f5bb07cbf828e4e18a8582e0)), closes [#208](https://github.com/oxabl-project/oxabl/issues/208)
* **semantic:** stop reporting classes that are not workspace classes ([d5a78e3](https://github.com/oxabl-project/oxabl/commit/d5a78e3b6f9c293699f7b8039107673cd1b417c9))
* **workspace:** validate run_extensions at config load ([df81dd9](https://github.com/oxabl-project/oxabl/commit/df81dd992aeb3a7bad07fadabdfb5ec46b5106e1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 1.0.0 to 2.0.0
    * oxabl_analyze bumped from 1.1.4 to 2.0.0
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_formatter bumped from 1.0.2 to 1.0.3
    * oxabl_index bumped from 1.0.3 to 2.0.0
    * oxabl_lint bumped from 1.1.1 to 2.0.0
    * oxabl_schema bumped from 0.3.0 to 0.3.1
    * oxabl_semantic bumped from 1.1.1 to 2.0.0
    * oxabl_workspace bumped from 1.0.3 to 2.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 1.0.1 to 1.0.2
    * oxabl_parser bumped from 1.0.4 to 2.0.0
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_schema bumped from 0.3.0 to 0.3.1

## [1.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v1.2.0...oxabl_pipeline-v1.2.1) (2026-10-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 1.1.3 to 1.1.4
    * oxabl_formatter bumped from 1.0.1 to 1.0.2
    * oxabl_index bumped from 1.0.2 to 1.0.3
    * oxabl_semantic bumped from 1.1.0 to 1.1.1
  * dev-dependencies
    * oxabl_parser bumped from 1.0.3 to 1.0.4

## [1.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v1.1.2...oxabl_pipeline-v1.2.0) (2026-09-21)


### Features

* **schema:** ship the OpenEdge metaschema so `_file` and friends resolve ([#189](https://github.com/oxabl-project/oxabl/issues/189)) ([0367b60](https://github.com/oxabl-project/oxabl/commit/0367b608273df8e20bb6c89495e27f23d8e50da2)), closes [#151](https://github.com/oxabl-project/oxabl/issues/151)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 1.1.2 to 1.1.3
    * oxabl_index bumped from 1.0.1 to 1.0.2
    * oxabl_schema bumped from 0.2.3 to 0.3.0
    * oxabl_semantic bumped from 1.0.3 to 1.1.0
  * dev-dependencies
    * oxabl_schema bumped from 0.2.3 to 0.3.0

## [1.1.2](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v1.1.1...oxabl_pipeline-v1.1.2) (2026-09-21)


### Bug Fixes

* analyze include roots as fragments ([#166](https://github.com/oxabl-project/oxabl/issues/166)) ([dba8a3c](https://github.com/oxabl-project/oxabl/commit/dba8a3cb0cdea9f753ae6e1161bd36aeb3014409))
* **preprocessor:** report a nested unresolvable include instead of dropping it ([#177](https://github.com/oxabl-project/oxabl/issues/177)) ([676dafe](https://github.com/oxabl-project/oxabl/commit/676dafe4f3b5b3dc1d98ed43342033f567a7f778))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 1.1.1 to 1.1.2
    * oxabl_formatter bumped from 1.0.0 to 1.0.1
    * oxabl_index bumped from 1.0.0 to 1.0.1
    * oxabl_schema bumped from 0.2.2 to 0.2.3
    * oxabl_semantic bumped from 1.0.2 to 1.0.3
    * oxabl_workspace bumped from 1.0.2 to 1.0.3
  * dev-dependencies
    * oxabl_parser bumped from 1.0.2 to 1.0.3
    * oxabl_schema bumped from 0.2.2 to 0.2.3

## [1.1.1](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v1.1.0...oxabl_pipeline-v1.1.1) (2026-08-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 1.1.0 to 1.1.1
    * oxabl_formatter bumped from 0.1.2 to 1.0.0
    * oxabl_index bumped from 0.1.2 to 1.0.0
    * oxabl_schema bumped from 0.2.1 to 0.2.2
    * oxabl_semantic bumped from 1.0.1 to 1.0.2
    * oxabl_style bumped from 0.1.0 to 0.2.0
    * oxabl_workspace bumped from 1.0.1 to 1.0.2
  * dev-dependencies
    * oxabl_parser bumped from 1.0.1 to 1.0.2
    * oxabl_schema bumped from 0.2.1 to 0.2.2

## [1.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v1.0.0...oxabl_pipeline-v1.1.0) (2026-08-12)


### Features

* answer who depends on this, and what must rebuild ([#164](https://github.com/oxabl-project/oxabl/issues/164)) ([9284e18](https://github.com/oxabl-project/oxabl/commit/9284e1887efb00788532209495108d750b1a97b8))
* the daemon session core, and the wire a client can afford ([#165](https://github.com/oxabl-project/oxabl/issues/165)) ([5184c04](https://github.com/oxabl-project/oxabl/commit/5184c0470ebe55c83241ef8c72a5976d4e6de235))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 1.0.0 to 1.1.0
    * oxabl_common bumped from 1.0.0 to 1.1.0
    * oxabl_formatter bumped from 0.1.1 to 0.1.2
    * oxabl_index bumped from 0.1.1 to 0.1.2
    * oxabl_schema bumped from 0.2.0 to 0.2.1
    * oxabl_semantic bumped from 1.0.0 to 1.0.1
    * oxabl_workspace bumped from 1.0.0 to 1.0.1
  * dev-dependencies
    * oxabl_lexer bumped from 1.0.0 to 1.0.1
    * oxabl_parser bumped from 1.0.0 to 1.0.1
    * oxabl_common bumped from 1.0.0 to 1.1.0
    * oxabl_schema bumped from 0.2.0 to 0.2.1

## [1.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v0.1.0...oxabl_pipeline-v1.0.0) (2026-08-04)


### ⚠ BREAKING CHANGES

* `SymbolTable::inherited_member_type` and `record_inherited_member_type` are removed; read `Symbol::data_type`.
* **pipeline:** `oxabl check` no longer reports parse conformance. It lints and reports formatting drift, and its --json shape has changed accordingly. The previous behaviour, report text, --json shape, and exit codes are available unchanged as `oxabl conformance`.

### Features

* judge the cross-file population, and drain the top of the unmodelled-statement suppression ([#153](https://github.com/oxabl-project/oxabl/issues/153)) ([a1e03e6](https://github.com/oxabl-project/oxabl/commit/a1e03e6e1484ebd1bf3a7e6b194c74df8affbc4b))
* **pipeline:** one shared lint and format run behind every client ([#140](https://github.com/oxabl-project/oxabl/issues/140)) ([58d961e](https://github.com/oxabl-project/oxabl/commit/58d961e7d9b77e8887c78ee69580e60cc07f279f))
* **pipeline:** wire cross-file resolution into every client, and prove they agree ([#148](https://github.com/oxabl-project/oxabl/issues/148)) ([967331b](https://github.com/oxabl-project/oxabl/commit/967331bc7b4a0ae288dc5398a9f1c01d4be9278a))


### Bug Fixes

* **pipeline:** unblock the release run by dropping the self dev-dependency ([#145](https://github.com/oxabl-project/oxabl/issues/145)) ([a6878dc](https://github.com/oxabl-project/oxabl/commit/a6878dc011cb3794a43c4e2ad93d5e200fea39bf))
* resolve PR [#140](https://github.com/oxabl-project/oxabl/issues/140) review findings ([#141](https://github.com/oxabl-project/oxabl/issues/141)) ([dd0849e](https://github.com/oxabl-project/oxabl/commit/dd0849ea72d38ee68c404af1d2414b093ef64459))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 0.1.0 to 1.0.0
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_formatter bumped from 0.1.0 to 0.1.1
    * oxabl_index bumped from 0.1.0 to 0.1.1
    * oxabl_schema bumped from 0.1.0 to 0.2.0
    * oxabl_semantic bumped from 0.1.0 to 1.0.0
    * oxabl_workspace bumped from 0.4.0 to 1.0.0
  * dev-dependencies
    * oxabl_ast bumped from 0.5.0 to 1.0.0
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_schema bumped from 0.1.0 to 0.2.0
