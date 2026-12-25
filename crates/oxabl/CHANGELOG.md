# Changelog

## [12.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v11.0.0...oxabl-v12.0.0) (2026-12-25)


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

* **build:** compile the classes of [build].entry_classes from their own directory ([#947](https://github.com/oxabl-project/oxabl/issues/947)) ([0664e19](https://github.com/oxabl-project/oxabl/commit/0664e1906e4df573d704d3d4f4a3e01e8274c2c3))
* **build:** keep the users of a class whose signature did not change ([#993](https://github.com/oxabl-project/oxabl/issues/993)) ([295e17a](https://github.com/oxabl-project/oxabl/commit/295e17a096ba9ee7715a9078ce96073d0d2a40a6))
* **build:** the class signature and schema use that a smaller compile key needs ([#979](https://github.com/oxabl-project/oxabl/issues/979)) ([0d8a3b6](https://github.com/oxabl-project/oxabl/commit/0d8a3b6edd3a8c47b7d4c1af69692ecf72796e96))
* **builtin:** built-in classes from a reflected catalog ([#872](https://github.com/oxabl-project/oxabl/issues/872)) ([3e4f393](https://github.com/oxabl-project/oxabl/commit/3e4f393a86942b21abb32f7214dac9b99161c9e8))
* **check:** baseline ratchet, whole-span baseline hashes, SARIF and GitHub output ([#959](https://github.com/oxabl-project/oxabl/issues/959)) ([abaee3d](https://github.com/oxabl-project/oxabl/commit/abaee3d77300e2f35e3e7da149a96c0b29d41d2e))
* **cli:** choose oxabl.toml by one rule, and read sources in the configured encoding everywhere ([#989](https://github.com/oxabl-project/oxabl/issues/989)) ([09e59eb](https://github.com/oxabl-project/oxabl/commit/09e59eba2a219609e748789f951c07e5e9e99690))
* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* **debug:** launch a class method, and confirm include breakpoints only where the AVM stops ([#967](https://github.com/oxabl-project/oxabl/issues/967)) ([f18c050](https://github.com/oxabl-project/oxabl/commit/f18c0508985ff0314974797ba77bf1d1e7a66a96))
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

* **build:** give each cache store its own directory on Windows, and make load-dependent tests wait for events ([#958](https://github.com/oxabl-project/oxabl/issues/958)) ([e047c99](https://github.com/oxabl-project/oxabl/commit/e047c99fb9e19a0a89bc15019b27bca622ae0e6b))
* **build:** say why a compile key changed, and keep the logs of a running view ([#952](https://github.com/oxabl-project/oxabl/issues/952)) ([f882794](https://github.com/oxabl-project/oxabl/commit/f88279427b1f70abf0b8aa93c0cc770fdc9d94de))
* **daemon:** keep one daemon after an update, and keep its exit reason ([#962](https://github.com/oxabl-project/oxabl/issues/962)) ([0016b01](https://github.com/oxabl-project/oxabl/commit/0016b01643325de45c3762368100c9055204cf9d))
* **dap:** connect to the AVM after it has started the wrapper ([#815](https://github.com/oxabl-project/oxabl/issues/815)) ([#970](https://github.com/oxabl-project/oxabl/issues/970)) ([a300523](https://github.com/oxabl-project/oxabl/commit/a300523aad87a4b4ca6974750223cb5f3b048414))
* **debug:** end or keep the AVM as asked, and refresh parameter hints ([#966](https://github.com/oxabl-project/oxabl/issues/966)) ([882af4a](https://github.com/oxabl-project/oxabl/commit/882af4a84113e8be8b67587e3bfdcd41e0f4c604))
* judge class names in headers and operands, and members of WinForms controls ([#963](https://github.com/oxabl-project/oxabl/issues/963)) ([216dd87](https://github.com/oxabl-project/oxabl/commit/216dd878b10a7c2ab4072166e56858543f046a9d))
* **parser:** accept more forms, end a token slice, refuse a misplaced colon ([#950](https://github.com/oxabl-project/oxabl/issues/950)) ([c841bd4](https://github.com/oxabl-project/oxabl/commit/c841bd466f09aa5aa00597b5c1cf39b30475cef0))
* **parser:** report no error on forms the compiler accepts, and find the lenses of a class faster ([#996](https://github.com/oxabl-project/oxabl/issues/996)) ([41f8d9b](https://github.com/oxabl-project/oxabl/commit/41f8d9b1738fef6faad09c67aa22a4c7dcb21a92))
* read nested references, unseen qualifiers and the fields that forms name ([#964](https://github.com/oxabl-project/oxabl/issues/964)) ([b4049e0](https://github.com/oxabl-project/oxabl/commit/b4049e06f5b718dade836bd3814bc8c63c3ca06a))
* **schema:** find every statement that names a table, and read db.table as a record ([#960](https://github.com/oxabl-project/oxabl/issues/960)) ([be1ef9e](https://github.com/oxabl-project/oxabl/commit/be1ef9e3a117288ccfff33769729e49914efc329))
* **vscode:** validate oxabl.toml in the editor, and wait for events in a build scenario ([#969](https://github.com/oxabl-project/oxabl/issues/969)) ([10806b7](https://github.com/oxabl-project/oxabl/commit/10806b78fc7ec4fa04342120c09ad8d95ba6bd26))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** parse the text of a shared include once ([#999](https://github.com/oxabl-project/oxabl/issues/999)) ([c58d693](https://github.com/oxabl-project/oxabl/commit/c58d693f6a5ff2d7dd74165eabbc162dd0e9118d))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))
* faster lexer, parser and names, token-equal edits in the daemon, local cache index, JSON proxy ([#943](https://github.com/oxabl-project/oxabl/issues/943)) ([b86c846](https://github.com/oxabl-project/oxabl/commit/b86c84650a66f43de360af6b8d94ea9bd6da4053))
* take back the slowdown of the new rules, and compare benchmarks before a merge ([#978](https://github.com/oxabl-project/oxabl/issues/978)) ([d0a88c9](https://github.com/oxabl-project/oxabl/commit/d0a88c9879666405e983a37869e30c407bf1503e))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_apimodel bumped from 0.1.0 to 0.2.0
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0
    * oxabl_dotnet bumped from 0.2.0 to 0.3.0
    * oxabl_preprocessor bumped from 0.12.4 to 0.13.0
    * oxabl_semantic bumped from 11.0.0 to 12.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_analyze bumped from 9.0.0 to 10.0.0
    * oxabl_pipeline bumped from 9.0.0 to 10.0.0
    * oxabl_lint bumped from 10.0.0 to 11.0.0
    * oxabl_lsp bumped from 7.0.0 to 8.0.0
    * oxabl_build bumped from 0.13.0 to 0.14.0
    * oxabl_daemon bumped from 0.14.0 to 0.15.0
    * oxabl_daemon_protocol bumped from 0.8.0 to 0.9.0
    * oxabl_dap bumped from 0.3.0 to 0.4.0
    * oxabl_formatter bumped from 5.0.4 to 6.0.0
    * oxabl_build_remote bumped from 0.4.0 to 0.4.1
    * oxabl_sys bumped from 0.2.0 to 0.2.1
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.8.0 to 0.9.0
    * oxabl_analyze bumped from 9.0.0 to 10.0.0
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_semantic bumped from 11.0.0 to 12.0.0
    * oxabl_parser bumped from 9.0.0 to 10.0.0
    * oxabl_schema bumped from 0.9.0 to 0.10.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0
    * oxabl_dotnet bumped from 0.2.0 to 0.3.0
    * oxabl_lexer bumped from 6.0.0 to 7.0.0
    * oxabl_pipeline bumped from 9.0.0 to 10.0.0
    * oxabl_flow bumped from 0.7.4 to 0.8.0
    * oxabl_handles bumped from 0.5.4 to 0.6.0
    * oxabl_scope bumped from 0.6.0 to 0.7.0
    * oxabl_effects bumped from 0.6.0 to 0.7.0
    * oxabl_nulls bumped from 0.6.0 to 0.7.0
    * oxabl_index bumped from 11.0.0 to 12.0.0

## [11.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v10.1.0...oxabl-v11.0.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **workspace:** read OXABL_DLC_SOURCES at the edge, not inside resolve ([#926](https://github.com/oxabl-project/oxabl/issues/926))
* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.
* **build:** read a cache.toml with the [login] table, and refuse one the client cannot read ([#909](https://github.com/oxabl-project/oxabl/issues/909))
* **schema:** oxabl check lints the configured .df files under its path and a .df file named on the command line, so a project with such a file can get new findings and a new exit code. The daemon contract goes from 8 to 9.
* **schema:** workspaces that list delta .df files see the folded schema, and SchemaLoader::load_file_alone is replaced by load_file_after.

### Features

* **build:** keep compiler warnings across builds and print a build log ([#924](https://github.com/oxabl-project/oxabl/issues/924)) ([4ecefa1](https://github.com/oxabl-project/oxabl/commit/4ecefa1e2852c077b0d68db689fe3b77dfe9397c))
* **schema:** .df files as a language, the .df rules and the schema tree from the daemon ([#908](https://github.com/oxabl-project/oxabl/issues/908)) ([40c7494](https://github.com/oxabl-project/oxabl/commit/40c7494f1e9c5b5cbe8070d343e96aac555ac2fd))
* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))
* **schema:** lossless .df tree, schema values and the first schema-aware code rules ([#906](https://github.com/oxabl-project/oxabl/issues/906)) ([0666138](https://github.com/oxabl-project/oxabl/commit/06661380f3dd6434ab72ea0e9ac46f923ac5fdfb))
* **workspace:** read sources in the single-byte code pages of OpenEdge ([#922](https://github.com/oxabl-project/oxabl/issues/922)) ([5e48a53](https://github.com/oxabl-project/oxabl/commit/5e48a53fc544f4b986b50091beabb72c1774780c))


### Bug Fixes

* **build:** give a compile key to units with macro-made includes, dead-branch includes and odd &IF conditions ([#923](https://github.com/oxabl-project/oxabl/issues/923)) ([fb6b210](https://github.com/oxabl-project/oxabl/commit/fb6b2102420bd9c377bb8b460a04f98fb0018911))
* **build:** read a cache.toml with the [login] table, and refuse one the client cannot read ([#909](https://github.com/oxabl-project/oxabl/issues/909)) ([1173f0a](https://github.com/oxabl-project/oxabl/commit/1173f0a1aff985873c681726db924f21967b6b5f)), closes [#814](https://github.com/oxabl-project/oxabl/issues/814)
* **deps:** move to oxabl-cache-client 0.6.0 (RUSTSEC-2026-0620, RUSTSEC-2026-0387) ([#937](https://github.com/oxabl-project/oxabl/issues/937)) ([08f3adc](https://github.com/oxabl-project/oxabl/commit/08f3adcf144478be9a142853455341db4ddcf9cf))
* **deps:** patch security advisories (salsa, rusqlite, serde_json, rustls, vite, vitest and others) ([#935](https://github.com/oxabl-project/oxabl/issues/935)) ([ff5690c](https://github.com/oxabl-project/oxabl/commit/ff5690cf33425c9782f6184e9e09e7f0127161c9))
* **lint:** the transaction, lock and access rules stay silent on a lost include and an unread base class ([#918](https://github.com/oxabl-project/oxabl/issues/918)) ([c45fe98](https://github.com/oxabl-project/oxabl/commit/c45fe98ff07510c4ec887dd33ef01dc7b749d790))
* **parser:** accept seven legal ABL forms that the parser rejected ([#925](https://github.com/oxabl-project/oxabl/issues/925)) ([0ecb64a](https://github.com/oxabl-project/oxabl/commit/0ecb64a67fec131c8afea9cdea0ca62eaa518b4c))
* **workspace:** read OXABL_DLC_SOURCES at the edge, not inside resolve ([#926](https://github.com/oxabl-project/oxabl/issues/926)) ([c5d8833](https://github.com/oxabl-project/oxabl/commit/c5d8833e012c1d705653db998345f659a3e54354))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 8.0.3 to 9.0.0
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_workspace bumped from 6.1.0 to 7.0.0
    * oxabl_preprocessor bumped from 0.12.3 to 0.12.4
    * oxabl_semantic bumped from 10.0.2 to 11.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0
    * oxabl_analyze bumped from 8.0.2 to 9.0.0
    * oxabl_pipeline bumped from 8.0.2 to 9.0.0
    * oxabl_lint bumped from 9.0.3 to 10.0.0
    * oxabl_lsp bumped from 6.0.3 to 7.0.0
    * oxabl_build bumped from 0.12.3 to 0.13.0
    * oxabl_daemon bumped from 0.13.2 to 0.14.0
    * oxabl_daemon_protocol bumped from 0.7.0 to 0.8.0
    * oxabl_formatter bumped from 5.0.3 to 5.0.4
    * oxabl_build_remote bumped from 0.3.5 to 0.4.0
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.7.0 to 0.8.0
    * oxabl_analyze bumped from 8.0.2 to 9.0.0
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_semantic bumped from 10.0.2 to 11.0.0
    * oxabl_parser bumped from 8.0.3 to 9.0.0
    * oxabl_schema bumped from 0.8.3 to 0.9.0
    * oxabl_workspace bumped from 6.1.0 to 7.0.0
    * oxabl_lexer bumped from 5.0.2 to 6.0.0
    * oxabl_pipeline bumped from 8.0.2 to 9.0.0
    * oxabl_flow bumped from 0.7.3 to 0.7.4
    * oxabl_handles bumped from 0.5.3 to 0.5.4
    * oxabl_scope bumped from 0.5.3 to 0.6.0
    * oxabl_effects bumped from 0.5.3 to 0.6.0
    * oxabl_nulls bumped from 0.5.3 to 0.6.0
    * oxabl_index bumped from 10.0.2 to 11.0.0

## [10.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v10.0.2...oxabl-v10.1.0) (2026-12-07)


### Features

* **cli:** add oxabl init to scaffold oxabl.toml ([#891](https://github.com/oxabl-project/oxabl/issues/891)) ([9136892](https://github.com/oxabl-project/oxabl/commit/913689214033c8e76fb95f9fcbace48209c4f583))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 8.0.2 to 8.0.3
    * oxabl_workspace bumped from 6.0.1 to 6.1.0
    * oxabl_preprocessor bumped from 0.12.2 to 0.12.3
    * oxabl_semantic bumped from 10.0.1 to 10.0.2
    * oxabl_schema bumped from 0.8.2 to 0.8.3
    * oxabl_analyze bumped from 8.0.1 to 8.0.2
    * oxabl_pipeline bumped from 8.0.1 to 8.0.2
    * oxabl_lint bumped from 9.0.2 to 9.0.3
    * oxabl_lsp bumped from 6.0.2 to 6.0.3
    * oxabl_build bumped from 0.12.2 to 0.12.3
    * oxabl_daemon bumped from 0.13.1 to 0.13.2
    * oxabl_formatter bumped from 5.0.2 to 5.0.3
    * oxabl_build_remote bumped from 0.3.4 to 0.3.5
  * dev-dependencies
    * oxabl_analyze bumped from 8.0.1 to 8.0.2
    * oxabl_semantic bumped from 10.0.1 to 10.0.2
    * oxabl_parser bumped from 8.0.2 to 8.0.3
    * oxabl_schema bumped from 0.8.2 to 0.8.3
    * oxabl_workspace bumped from 6.0.1 to 6.1.0
    * oxabl_pipeline bumped from 8.0.1 to 8.0.2
    * oxabl_flow bumped from 0.7.2 to 0.7.3
    * oxabl_handles bumped from 0.5.2 to 0.5.3
    * oxabl_scope bumped from 0.5.2 to 0.5.3
    * oxabl_effects bumped from 0.5.2 to 0.5.3
    * oxabl_nulls bumped from 0.5.2 to 0.5.3
    * oxabl_index bumped from 10.0.1 to 10.0.2

## [10.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl-v10.0.1...oxabl-v10.0.2) (2026-12-06)


### Bug Fixes

* **lint:** keep LINT0002 and LINT0006 silent for a name that a skipped &IF branch reads ([#564](https://github.com/oxabl-project/oxabl/issues/564)) ([#886](https://github.com/oxabl-project/oxabl/issues/886)) ([c218a45](https://github.com/oxabl-project/oxabl/commit/c218a458e634e6b1e43e8a1ae23aae8585f7a698))
* release blockers in format, lint, completion, references and the subtype index ([#882](https://github.com/oxabl-project/oxabl/issues/882)) ([1198e8d](https://github.com/oxabl-project/oxabl/commit/1198e8d799d13a38503c2d6d4108b55e160b00ce))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 8.0.1 to 8.0.2
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_workspace bumped from 6.0.0 to 6.0.1
    * oxabl_preprocessor bumped from 0.12.1 to 0.12.2
    * oxabl_semantic bumped from 10.0.0 to 10.0.1
    * oxabl_schema bumped from 0.8.1 to 0.8.2
    * oxabl_analyze bumped from 8.0.0 to 8.0.1
    * oxabl_pipeline bumped from 8.0.0 to 8.0.1
    * oxabl_lint bumped from 9.0.1 to 9.0.2
    * oxabl_lsp bumped from 6.0.1 to 6.0.2
    * oxabl_build bumped from 0.12.1 to 0.12.2
    * oxabl_daemon bumped from 0.13.0 to 0.13.1
    * oxabl_formatter bumped from 5.0.1 to 5.0.2
    * oxabl_build_remote bumped from 0.3.3 to 0.3.4
  * dev-dependencies
    * oxabl_analyze bumped from 8.0.0 to 8.0.1
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_semantic bumped from 10.0.0 to 10.0.1
    * oxabl_parser bumped from 8.0.1 to 8.0.2
    * oxabl_schema bumped from 0.8.1 to 0.8.2
    * oxabl_workspace bumped from 6.0.0 to 6.0.1
    * oxabl_lexer bumped from 5.0.1 to 5.0.2
    * oxabl_pipeline bumped from 8.0.0 to 8.0.1
    * oxabl_flow bumped from 0.7.1 to 0.7.2
    * oxabl_handles bumped from 0.5.1 to 0.5.2
    * oxabl_scope bumped from 0.5.1 to 0.5.2
    * oxabl_effects bumped from 0.5.1 to 0.5.2
    * oxabl_nulls bumped from 0.5.1 to 0.5.2
    * oxabl_index bumped from 10.0.0 to 10.0.1

## [10.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl-v10.0.0...oxabl-v10.0.1) (2026-12-04)


### Bug Fixes

* **build:** replace a build store of oxabl 9.0.0 instead of failing on it ([#871](https://github.com/oxabl-project/oxabl/issues/871)) ([600373e](https://github.com/oxabl-project/oxabl/commit/600373ec8b65ceefab84ef5a2651b8fe69aae0ef))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_lsp bumped from 6.0.0 to 6.0.1
    * oxabl_build bumped from 0.12.0 to 0.12.1
    * oxabl_build_remote bumped from 0.3.2 to 0.3.3

## [10.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v9.0.0...oxabl-v10.0.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 8.0.0 to 8.0.1
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_workspace bumped from 5.0.0 to 6.0.0
    * oxabl_dotnet bumped from 0.1.0 to 0.2.0
    * oxabl_preprocessor bumped from 0.12.0 to 0.12.1
    * oxabl_semantic bumped from 9.0.0 to 10.0.0
    * oxabl_schema bumped from 0.8.0 to 0.8.1
    * oxabl_analyze bumped from 7.0.0 to 8.0.0
    * oxabl_pipeline bumped from 7.0.0 to 8.0.0
    * oxabl_lint bumped from 9.0.0 to 9.0.1
    * oxabl_lsp bumped from 5.0.0 to 6.0.0
    * oxabl_build bumped from 0.11.0 to 0.12.0
    * oxabl_daemon bumped from 0.12.0 to 0.13.0
    * oxabl_daemon_protocol bumped from 0.6.0 to 0.7.0
    * oxabl_dap bumped from 0.2.0 to 0.3.0
    * oxabl_formatter bumped from 5.0.0 to 5.0.1
    * oxabl_build_remote bumped from 0.3.1 to 0.3.2
    * oxabl_sys bumped from 0.1.0 to 0.2.0
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.6.0 to 0.7.0
    * oxabl_analyze bumped from 7.0.0 to 8.0.0
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_semantic bumped from 9.0.0 to 10.0.0
    * oxabl_parser bumped from 8.0.0 to 8.0.1
    * oxabl_schema bumped from 0.8.0 to 0.8.1
    * oxabl_workspace bumped from 5.0.0 to 6.0.0
    * oxabl_dotnet bumped from 0.1.0 to 0.2.0
    * oxabl_lexer bumped from 5.0.0 to 5.0.1
    * oxabl_pipeline bumped from 7.0.0 to 8.0.0
    * oxabl_flow bumped from 0.7.0 to 0.7.1
    * oxabl_handles bumped from 0.5.0 to 0.5.1
    * oxabl_scope bumped from 0.5.0 to 0.5.1
    * oxabl_effects bumped from 0.5.0 to 0.5.1
    * oxabl_nulls bumped from 0.5.0 to 0.5.1
    * oxabl_index bumped from 9.0.0 to 10.0.0

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v8.0.0...oxabl-v9.0.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708))
* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **build:** compile views (listing, debug list, XREF, preprocess) and check syntax ([#691](https://github.com/oxabl-project/oxabl/issues/691)) ([da52980](https://github.com/oxabl-project/oxabl/commit/da5298038b0788db7254a09787351b624426d065))
* **build:** key encrypted units by the files they could read ([#719](https://github.com/oxabl-project/oxabl/issues/719)) ([4a02a38](https://github.com/oxabl-project/oxabl/commit/4a02a38e42a0dfc023b01ea328ab06959f617b39))
* **build:** run an optional startup program in each build worker ([#730](https://github.com/oxabl-project/oxabl/issues/730)) ([8954534](https://github.com/oxabl-project/oxabl/commit/895453431630d89c450bd842e167dcf4e3cc7b43))
* **dap:** debug include files and map paths between the editor and the AVM ([#744](https://github.com/oxabl-project/oxabl/issues/744)) ([e2a94f6](https://github.com/oxabl-project/oxabl/commit/e2a94f62c2bd19bf22b3113188d81165c6d290a1))
* **dap:** debug PASOE code, conditions and logpoints, set a variable, and read members by their plain name ([#817](https://github.com/oxabl-project/oxabl/issues/817)) ([78b654a](https://github.com/oxabl-project/oxabl/commit/78b654a0c72dcba7c8b355ad4c516e78937fa08f))
* **dap:** show the variables of a stopped program and evaluate references ([#738](https://github.com/oxabl-project/oxabl/issues/738)) ([05d1b8f](https://github.com/oxabl-project/oxabl/commit/05d1b8faeb5cd8323969d7c85abe803270c19339))
* **debug:** add oxabl debug-adapter for classic AVM sessions ([#733](https://github.com/oxabl-project/oxabl/issues/733)) ([fc04ee2](https://github.com/oxabl-project/oxabl/commit/fc04ee28ecbdfc70985c726168e567d4b7224ee0))
* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lint:** report a method or function that can end without RETURN ([#674](https://github.com/oxabl-project/oxabl/issues/674)) ([e2f0381](https://github.com/oxabl-project/oxabl/commit/e2f03817122d3468cdfec7fe005a03f3755e83ce))
* **lsp:** close out code completion: first base on open, budget and match tests ([#729](https://github.com/oxabl-project/oxabl/issues/729)) ([de20fd3](https://github.com/oxabl-project/oxabl/commit/de20fd3b321d261091a4f3ad93033e84e1952947))
* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))
* **lsp:** complete types after AS, NEW and INHERITS with the USING edit ([#678](https://github.com/oxabl-project/oxabl/issues/678)) ([109172e](https://github.com/oxabl-project/oxabl/commit/109172e10b6a683babc6b8bc6a1a8ff2b38465c5))
* **lsp:** fill the arguments of a call chosen from completion ([#621](https://github.com/oxabl-project/oxabl/issues/621)) ([e05a849](https://github.com/oxabl-project/oxabl/commit/e05a84915752a68d79b2a92a46e4dc0edf5fc7fc))
* **lsp:** fill the arguments of method and constructor calls ([#687](https://github.com/oxabl-project/oxabl/issues/687)) ([b456d74](https://github.com/oxabl-project/oxabl/commit/b456d74127980d89402f4a17b0f7ccbc1ab1fec6))
* **lsp:** offer the record phrase options after a WHERE condition ([#680](https://github.com/oxabl-project/oxabl/issues/680)) ([afbfefb](https://github.com/oxabl-project/oxabl/commit/afbfefba2b7c75c125c66577fa25ce896400e6f5))
* **lsp:** rename symbol ([#724](https://github.com/oxabl-project/oxabl/issues/724)) ([2c59298](https://github.com/oxabl-project/oxabl/commit/2c59298e6b879509748f700fd07411c79144b3e5))
* **lsp:** source actions to fix keyword case and expand abbreviations ([#690](https://github.com/oxabl-project/oxabl/issues/690)) ([55e75ca](https://github.com/oxabl-project/oxabl/commit/55e75cadc42fdb34008fc268f4f481a462a5b31d))
* **lsp:** source actions to organize USINGs and strip AppBuilder markup ([#709](https://github.com/oxabl-project/oxabl/issues/709)) ([f8701a4](https://github.com/oxabl-project/oxabl/commit/f8701a4636fc649274ea7e375256be57a2cf77f5))
* **mcp:** an MCP server over the daemon for coding agents ([#683](https://github.com/oxabl-project/oxabl/issues/683)) ([09d5165](https://github.com/oxabl-project/oxabl/commit/09d5165443dbb0b5c87ba8556ca4d0b06c91ed3b))
* **release:** a Windows x86_64 binary and a PowerShell installer ([#689](https://github.com/oxabl-project/oxabl/issues/689)) ([b52fbc6](https://github.com/oxabl-project/oxabl/commit/b52fbc69778f66cf7ac841c1e39563f47f7bb3b8))
* **tools:** let agents build and read compile views ([#720](https://github.com/oxabl-project/oxabl/issues/720)) ([7264dab](https://github.com/oxabl-project/oxabl/commit/7264daba07b20037a50b65ca3d58d87a43f57e13))
* **vscode:** add a documentation view with the page at the cursor ([#734](https://github.com/oxabl-project/oxabl/issues/734)) ([e2b6ce2](https://github.com/oxabl-project/oxabl/commit/e2b6ce24ed0100e44dc29ae6f5ae5d077dd82ea2))
* **vscode:** debug ABL programs with oxabl debug-adapter ([#739](https://github.com/oxabl-project/oxabl/issues/739)) ([72faa4f](https://github.com/oxabl-project/oxabl/commit/72faa4f35f1c2295700e917e55a8cabd213b9344))
* **vscode:** highlight the read-only side of a diff ([#725](https://github.com/oxabl-project/oxabl/issues/725)) ([e3d91bf](https://github.com/oxabl-project/oxabl/commit/e3d91bf70555e7875062127c65c0bb4f53b17ff4))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708)) ([09c0908](https://github.com/oxabl-project/oxabl/commit/09c090804493e4792acd2066de13173c1aa376db))
* **vscode:** run a program and open the OpenEdge tools ([#726](https://github.com/oxabl-project/oxabl/issues/726)) ([d3bb0f2](https://github.com/oxabl-project/oxabl/commit/d3bb0f23fbc684ba469b2ff17a4198266d83bbdc))
* **vscode:** start one language server for each workspace folder ([#646](https://github.com/oxabl-project/oxabl/issues/646)) ([264452c](https://github.com/oxabl-project/oxabl/commit/264452c61ca124bdd8724a5f3787087df3d9be60)), closes [#633](https://github.com/oxabl-project/oxabl/issues/633)


### Bug Fixes

* **build:** plan a unit that no build compiled as new in every plan ([#732](https://github.com/oxabl-project/oxabl/issues/732)) ([1208f7b](https://github.com/oxabl-project/oxabl/commit/1208f7bb7db1a946a754edf43e07fdab93f5f83c))
* **index:** count references in strings and split definitions, and document the unresolved include cost ([#679](https://github.com/oxabl-project/oxabl/issues/679)) ([262d6ff](https://github.com/oxabl-project/oxabl/commit/262d6ff274c351b45191e185befc4cf47c35fb2a))
* **lsp:** bound the wait for the daemon's initialize answer ([#661](https://github.com/oxabl-project/oxabl/issues/661)) ([fee5462](https://github.com/oxabl-project/oxabl/commit/fee5462fbdb0f5e9598b3c9b7a34d5edc6b1ebb9))
* **parser:** read the access mode, STATIC and serialization of VAR ([#659](https://github.com/oxabl-project/oxabl/issues/659)) ([7dedb69](https://github.com/oxabl-project/oxabl/commit/7dedb698f87a6d78b8f05379ef3b293ae56ab615))
* **parser:** read the record phrase options as the compiler does ([#675](https://github.com/oxabl-project/oxabl/issues/675)) ([6687ea3](https://github.com/oxabl-project/oxabl/commit/6687ea3d2501cade4e27be793cf9490447acf765))
* **parser:** refuse VAR LIKE and keep the parameters of PUBLISH ... FROM ([#676](https://github.com/oxabl-project/oxabl/issues/676)) ([8cea2ef](https://github.com/oxabl-project/oxabl/commit/8cea2ef736eb1a556a833ed7c3d78339bd637a67))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* **self-update:** retry the check of a new binary that another thread holds open ([#698](https://github.com/oxabl-project/oxabl/issues/698)) ([3b8e2b3](https://github.com/oxabl-project/oxabl/commit/3b8e2b352a19965e10a7116de851e540ae371f35))
* **semantic:** resolve members of a class variable defined in a DO block ([#669](https://github.com/oxabl-project/oxabl/issues/669)) ([7f2ec7a](https://github.com/oxabl-project/oxabl/commit/7f2ec7ab422f5afdbef5e488b4ee441aedbe144b))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **check:** lex and parse an unexpanded root once for the format check and the analysis ([#648](https://github.com/oxabl-project/oxabl/issues/648)) ([d9981f8](https://github.com/oxabl-project/oxabl/commit/d9981f8b7112cac7becd879647466617f37156d6))
* **daemon:** lex and parse a buffer once for each revision ([#650](https://github.com/oxabl-project/oxabl/issues/650)) ([2f77c39](https://github.com/oxabl-project/oxabl/commit/2f77c3978c1edc904aba71fa37814986fa737098))
* **daemon:** share the facts of a workspace pass across its threads and keep the file list ([#647](https://github.com/oxabl-project/oxabl/issues/647)) ([c44af58](https://github.com/oxabl-project/oxabl/commit/c44af589f375ce9e1ab9b9ad3ca6ca89ca8ce792))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
    * oxabl_preprocessor bumped from 0.11.0 to 0.12.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_analyze bumped from 6.0.0 to 7.0.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
    * oxabl_lint bumped from 8.0.0 to 9.0.0
    * oxabl_lsp bumped from 4.0.0 to 5.0.0
    * oxabl_daemon bumped from 0.11.0 to 0.12.0
    * oxabl_daemon_protocol bumped from 0.5.0 to 0.6.0
    * oxabl_dap bumped from 0.1.0 to 0.2.0
    * oxabl_formatter bumped from 4.0.0 to 5.0.0
    * oxabl_build bumped from 0.10.0 to 0.11.0
    * oxabl_build_remote bumped from 0.3.0 to 0.3.1
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.5.0 to 0.6.0
    * oxabl_analyze bumped from 6.0.0 to 7.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_handles bumped from 0.4.0 to 0.5.0
    * oxabl_scope bumped from 0.4.0 to 0.5.0
    * oxabl_effects bumped from 0.4.0 to 0.5.0
    * oxabl_nulls bumped from 0.4.0 to 0.5.0
    * oxabl_index bumped from 8.0.0 to 9.0.0

## [8.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v7.0.0...oxabl-v8.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Features

* **lsp:** complete the members of a class after obj: ([#620](https://github.com/oxabl-project/oxabl/issues/620)) ([c5f0f8d](https://github.com/oxabl-project/oxabl/commit/c5f0f8d6b232b74b1b83e1242b1cac310f39b779))
* **lsp:** show a parameter include as one entry in signature help, hints and hover ([#619](https://github.com/oxabl-project/oxabl/issues/619)) ([d278cc6](https://github.com/oxabl-project/oxabl/commit/d278cc6e2aaa0d40943ef7ac562e5e015cee0d70))


### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))
* **daemon:** keep the subtype index and build it in the background after the first request ([#622](https://github.com/oxabl-project/oxabl/issues/622)) ([57c62aa](https://github.com/oxabl-project/oxabl/commit/57c62aa199dc7781021a9d279fb60bd9102c182d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 6.0.0 to 7.0.0
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_workspace bumped from 3.8.0 to 4.0.0
    * oxabl_preprocessor bumped from 0.10.0 to 0.11.0
    * oxabl_semantic bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0
    * oxabl_analyze bumped from 5.0.0 to 6.0.0
    * oxabl_pipeline bumped from 5.0.0 to 6.0.0
    * oxabl_lint bumped from 7.0.0 to 8.0.0
    * oxabl_lsp bumped from 3.6.0 to 4.0.0
    * oxabl_daemon bumped from 0.10.0 to 0.11.0
    * oxabl_build bumped from 0.9.2 to 0.10.0
    * oxabl_build_remote bumped from 0.2.15 to 0.3.0
    * oxabl_formatter bumped from 3.0.0 to 4.0.0
    * oxabl_style bumped from 0.2.1 to 0.3.0
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.4.1 to 0.5.0
    * oxabl_analyze bumped from 5.0.0 to 6.0.0
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_semantic bumped from 7.0.0 to 8.0.0
    * oxabl_parser bumped from 6.0.0 to 7.0.0
    * oxabl_schema bumped from 0.6.2 to 0.7.0
    * oxabl_workspace bumped from 3.8.0 to 4.0.0
    * oxabl_lexer bumped from 3.0.0 to 4.0.0
    * oxabl_pipeline bumped from 5.0.0 to 6.0.0
    * oxabl_flow bumped from 0.5.2 to 0.6.0
    * oxabl_handles bumped from 0.3.2 to 0.4.0
    * oxabl_scope bumped from 0.3.2 to 0.4.0
    * oxabl_effects bumped from 0.3.11 to 0.4.0
    * oxabl_nulls bumped from 0.3.2 to 0.4.0
    * oxabl_index bumped from 7.0.0 to 8.0.0

## [7.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v6.1.0...oxabl-v7.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **lexer:** `TokenValue::String` is now only the normalized spelling of an escaped identifier. A string literal, a date constant and an include reference have `TokenValue::Text { start, end }`; read the text with `Token::text(source)`.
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

* **check:** report a parse error inside an include at the include site ([#528](https://github.com/oxabl-project/oxabl/issues/528)) ([a5339bb](https://github.com/oxabl-project/oxabl/commit/a5339bb33cdd305f0e8ca2bf6c1676fb91246487))
* **daemon:** exit when the workspace root is gone or no client is left ([#588](https://github.com/oxabl-project/oxabl/issues/588)) ([f5bc646](https://github.com/oxabl-project/oxabl/commit/f5bc6466dc6384975ee46c2576e80e5609ae985f))
* **effects:** a read of an unknown table makes the summary partial ([#530](https://github.com/oxabl-project/oxabl/issues/530)) ([8a2d523](https://github.com/oxabl-project/oxabl/commit/8a2d52344165c87ef2b8cd428c79ee3bab9b1215))
* **lsp:** an edit no longer waits for a running diagnostics analysis ([#609](https://github.com/oxabl-project/oxabl/issues/609)) ([5a5e83f](https://github.com/oxabl-project/oxabl/commit/5a5e83f26c7f9051de5a62b1e69956fcbad39b24))
* **lsp:** the proxy and the daemon never wait on each other ([#578](https://github.com/oxabl-project/oxabl/issues/578)) ([0563621](https://github.com/oxabl-project/oxabl/commit/056362150cd9572882909b436ece4758ab78d775))
* **lsp:** wait for a slow daemon start ([#545](https://github.com/oxabl-project/oxabl/issues/545)) ([8445706](https://github.com/oxabl-project/oxabl/commit/8445706fc1fa4ecd00a4d70335fef03cfffd8bc7))
* **navigation:** compare parameter lists after preprocessing ([#568](https://github.com/oxabl-project/oxabl/issues/568)) ([a8183ec](https://github.com/oxabl-project/oxabl/commit/a8183ecfd583132f2a0f4ab2f73f97a5b79657c8))
* **parser:** a CREATE whose tail does not parse leaves a parse error ([068cfa8](https://github.com/oxabl-project/oxabl/commit/068cfa830a0d911686cca9069d83e85bc678288f))
* **parser:** a USING read in a rewound CREATE does not reach an earlier statement ([27405e4](https://github.com/oxabl-project/oxabl/commit/27405e4ec81b3ac732de7ea30732014782effc72))
* **preprocessor:** fill {N} in a nested include reference inside an include ([6e7e30d](https://github.com/oxabl-project/oxabl/commit/6e7e30d841be0e5853b6626405a70ac6d437e89c))


### Performance Improvements

* **bench:** end-to-end and memory benchmarks, and a generated ERP-sized workspace ([#569](https://github.com/oxabl-project/oxabl/issues/569)) ([e819edc](https://github.com/oxabl-project/oxabl/commit/e819edcfd261e43755178e6e20c44cc650b757e4))
* **check:** build each file's SourceMap once ([#571](https://github.com/oxabl-project/oxabl/issues/571)) ([2285153](https://github.com/oxabl-project/oxabl/commit/2285153fbd06ff75129daa8797c53ea7e01789e8))
* **check:** find SHARED producers with one expansion and a token scan ([#582](https://github.com/oxabl-project/oxabl/issues/582)) ([c0da43d](https://github.com/oxabl-project/oxabl/commit/c0da43da8f68f284a421fa5e7c9cbb235cf76a2d))
* **check:** index each file once for the run, and design one unit for each text ([#591](https://github.com/oxabl-project/oxabl/issues/591)) ([e0793f4](https://github.com/oxabl-project/oxabl/commit/e0793f470b87704020328d26fe4b495ab27d9cdb))
* **check:** spell and resolve each include path once ([#608](https://github.com/oxabl-project/oxabl/issues/608)) ([793a0d9](https://github.com/oxabl-project/oxabl/commit/793a0d94b98ba7c498b7f941ff9b02e8957cfe0a))
* **daemon:** analyse only the changed files in the workspace pass after an edit ([#594](https://github.com/oxabl-project/oxabl/issues/594)) ([cc5ca85](https://github.com/oxabl-project/oxabl/commit/cc5ca85f471f25bc426a56ab5e645b99fe75c5d6))
* **formatter:** lex the source once for the caller and once for the candidate ([#579](https://github.com/oxabl-project/oxabl/issues/579)) ([89ab4c3](https://github.com/oxabl-project/oxabl/commit/89ab4c3f60acee45e14890574eebdc5d6fdba1e5))
* **index:** read the tokens, not a parse, to tell if a file may be expanded ([#581](https://github.com/oxabl-project/oxabl/issues/581)) ([fdc4a50](https://github.com/oxabl-project/oxabl/commit/fdc4a507c6c661e0c060b6ff9222c3cc02217359))
* **lexer:** keep the text of a literal as its place in the source ([#593](https://github.com/oxabl-project/oxabl/issues/593)) ([0f6ac35](https://github.com/oxabl-project/oxabl/commit/0f6ac35554c111b45456974eeb2e2152f4a97f46))
* **lsp:** resolve the reference lenses of a file in one search ([#592](https://github.com/oxabl-project/oxabl/issues/592)) ([91d9306](https://github.com/oxabl-project/oxabl/commit/91d930645dbc1d54ae5e9ec4a3c0eddc194bfc9b))
* **schema:** cache the loaded schema between runs and parse .df words without strings ([#590](https://github.com/oxabl-project/oxabl/issues/590)) ([03b035a](https://github.com/oxabl-project/oxabl/commit/03b035ae384c95a461a33cfacf9017f5bb881d6b))
* **semantic:** find the scope of a statement in a table, and shrink a scope to 48 bytes ([#584](https://github.com/oxabl-project/oxabl/issues/584)) ([258f393](https://github.com/oxabl-project/oxabl/commit/258f393c9f582c77eeb3a4c38defe87a963b2339))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 5.0.1 to 6.0.0
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_workspace bumped from 3.7.1 to 3.8.0
    * oxabl_preprocessor bumped from 0.9.1 to 0.10.0
    * oxabl_semantic bumped from 6.0.1 to 7.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2
    * oxabl_analyze bumped from 4.5.0 to 5.0.0
    * oxabl_pipeline bumped from 4.1.0 to 5.0.0
    * oxabl_lint bumped from 6.0.1 to 7.0.0
    * oxabl_lsp bumped from 3.5.0 to 3.6.0
    * oxabl_daemon bumped from 0.9.0 to 0.10.0
    * oxabl_build bumped from 0.9.1 to 0.9.2
    * oxabl_build_remote bumped from 0.2.14 to 0.2.15
    * oxabl_formatter bumped from 2.1.3 to 3.0.0
  * dev-dependencies
    * oxabl_analyze bumped from 4.5.0 to 5.0.0
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_semantic bumped from 6.0.1 to 7.0.0
    * oxabl_parser bumped from 5.0.1 to 6.0.0
    * oxabl_schema bumped from 0.6.1 to 0.6.2
    * oxabl_workspace bumped from 3.7.1 to 3.8.0
    * oxabl_lexer bumped from 2.0.5 to 3.0.0
    * oxabl_pipeline bumped from 4.1.0 to 5.0.0
    * oxabl_flow bumped from 0.5.1 to 0.5.2
    * oxabl_handles bumped from 0.3.1 to 0.3.2
    * oxabl_scope bumped from 0.3.1 to 0.3.2
    * oxabl_effects bumped from 0.3.10 to 0.3.11
    * oxabl_nulls bumped from 0.3.1 to 0.3.2
    * oxabl_index bumped from 6.0.1 to 7.0.0

## [6.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v6.0.0...oxabl-v6.1.0) (2026-11-25)


### Features

* **cli:** oxabl skill show and install, and refresh the skill on self-update ([13fcc0c](https://github.com/oxabl-project/oxabl/commit/13fcc0c905c1c4d2736c9f61e17511c22b7d5351))
* **cli:** oxabl skill, an agent skill that ships with the binary ([7d29bc9](https://github.com/oxabl-project/oxabl/commit/7d29bc97074c5a065cee0c11f72dd163b47092c3))
* **cli:** ship the real skill files and drop the placeholder reference ([b0d1ad4](https://github.com/oxabl-project/oxabl/commit/b0d1ad4fb8353f1ea1d9abc0d721297be9c316cb))
* **cli:** skill install keeps one user store and links it from the agent folders ([b290347](https://github.com/oxabl-project/oxabl/commit/b290347859f2fda5d0058b14dbf19e1eecdc7a56))
* **cli:** the skill's edit loop fixes only new findings, and its oxabl.toml samples name the workspace ([0f50bea](https://github.com/oxabl-project/oxabl/commit/0f50bea189c12f0823f6303d6609334f8f188626))
* **install:** print how to install the agent skill ([16aade5](https://github.com/oxabl-project/oxabl/commit/16aade546ed3a2943a358d6f1cdd8253e0e28268))
* **lsp:** semantic tokens for the names oxabl resolves ([0e04b4c](https://github.com/oxabl-project/oxabl/commit/0e04b4c154c2811773002c1c2dffe56c86a3151a))
* **vscode:** ABL snippets in the project's keyword case ([18102bd](https://github.com/oxabl-project/oxabl/commit/18102bdec3375d3e2b26c3f26336143578b9f169))


### Bug Fixes

* **cli:** skill install --force moves a foreign entry out of the skills folders ([e055b5f](https://github.com/oxabl-project/oxabl/commit/e055b5f0d5204d4e8e37e3aea836de8b2e8ec048))
* **cli:** skill install owns only the files it wrote, writes through symlinks and checks every target first ([0e36c9b](https://github.com/oxabl-project/oxabl/commit/0e36c9b1fa02c7377b47268319d9a7e81c33fd89))
* **cli:** skill install refuses a symlink inside a target and treats a current copy without a manifest as current ([35392e4](https://github.com/oxabl-project/oxabl/commit/35392e4a559305f7583320e1fa63cf7a6472ddd6))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 5.0.0 to 5.0.1
    * oxabl_lexer bumped from 2.0.4 to 2.0.5
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_workspace bumped from 3.7.0 to 3.7.1
    * oxabl_preprocessor bumped from 0.9.0 to 0.9.1
    * oxabl_semantic bumped from 6.0.0 to 6.0.1
    * oxabl_schema bumped from 0.6.0 to 0.6.1
    * oxabl_analyze bumped from 4.4.0 to 4.5.0
    * oxabl_pipeline bumped from 4.0.0 to 4.1.0
    * oxabl_lint bumped from 6.0.0 to 6.0.1
    * oxabl_lsp bumped from 3.4.0 to 3.5.0
    * oxabl_daemon bumped from 0.8.0 to 0.9.0
    * oxabl_build bumped from 0.9.0 to 0.9.1
    * oxabl_build_remote bumped from 0.2.13 to 0.2.14
    * oxabl_formatter bumped from 2.1.2 to 2.1.3
  * dev-dependencies
    * oxabl_analyze bumped from 4.4.0 to 4.5.0
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_schema bumped from 0.6.0 to 0.6.1
    * oxabl_workspace bumped from 3.7.0 to 3.7.1
    * oxabl_pipeline bumped from 4.0.0 to 4.1.0
    * oxabl_flow bumped from 0.5.0 to 0.5.1
    * oxabl_handles bumped from 0.3.0 to 0.3.1
    * oxabl_scope bumped from 0.3.0 to 0.3.1
    * oxabl_effects bumped from 0.3.9 to 0.3.10
    * oxabl_nulls bumped from 0.3.0 to 0.3.1
    * oxabl_index bumped from 6.0.0 to 6.0.1

## [6.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.9.0...oxabl-v6.0.0) (2026-11-24)


### ⚠ BREAKING CHANGES

* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB
* **semantic:** stop SEM0001 false duplicates

### Features

* **cli:** includers of an include finding, check --summary, TX rules bench ([3d32752](https://github.com/oxabl-project/oxabl/commit/3d32752667d399a74b8c5ff855528ebcf3013764))
* **lsp:** dim inactive preprocessor regions ([cc57d5e](https://github.com/oxabl-project/oxabl/commit/cc57d5efd24bbb6b6880abc6276ec0f7460133f6))
* **lsp:** find references and the call hierarchy ([4fbab73](https://github.com/oxabl-project/oxabl/commit/4fbab733b91d8594a30071b5515bdd5b1cf73703))
* **lsp:** folding and selection ranges from the syntax tree ([39ffd97](https://github.com/oxabl-project/oxabl/commit/39ffd97cfc343ee634472870c8d676b42f5200de))
* **lsp:** highlight the other uses of the name under the cursor ([47df7a5](https://github.com/oxabl-project/oxabl/commit/47df7a5a62c4b76358ef6a7c45a4336014561736))
* **lsp:** hover with types, signatures, built-in docs and schema fields ([ca50283](https://github.com/oxabl-project/oxabl/commit/ca502838f6343f5f28a225df5e8b64020b304263))
* **lsp:** inlay hints for locks, index, buffer scope and transactions ([5358467](https://github.com/oxabl-project/oxabl/commit/535846717f49af4de07e31280201cd7f76de8cbd))
* **lsp:** related locations on unknown-value and handle-leak diagnostics ([2bd42ec](https://github.com/oxabl-project/oxabl/commit/2bd42ec174d6051e58327e78277516accbdb172b))
* **lsp:** schema browser for the configured .df files ([09e1661](https://github.com/oxabl-project/oxabl/commit/09e166179a76347d56d8e9b173d9e62f8e4865fb))
* **lsp:** show a routine's database effects on hover ([772b5c6](https://github.com/oxabl-project/oxabl/commit/772b5c6943c456e18f080cb1ab7bc6dc89550e62))
* **lsp:** show the editor a daemon of another version ([4870036](https://github.com/oxabl-project/oxabl/commit/48700369252158265bc3fe75f50741103b869fa5))
* **parser:** head-parse PROMPT-FOR, GET, CLOSE, REPOSITION, CLEAR, ACCUMULATE, COLOR and COPY-LOB ([8e14ef7](https://github.com/oxabl-project/oxabl/commit/8e14ef72ecfac9f8e8d32b62ad5f5aba847158eb))
* **workspace:** detect XCODE-encrypted source and skip it with one message ([a07fa67](https://github.com/oxabl-project/oxabl/commit/a07fa6756fa4dafdd4e408ba36cce8815b90c854))


### Bug Fixes

* **analysis:** look up substitution sites in a set, not a list ([70c2fbe](https://github.com/oxabl-project/oxabl/commit/70c2fbe8fdbbe07a0290368a87865c68ebe3d3bc))
* **daemon:** exit after an idle timeout and remove the registration ([94a4214](https://github.com/oxabl-project/oxabl/commit/94a4214272c16c653ce4ed3ae60302c6aa89a22b))
* **effects:** LIKE temp-tables keep their inherited indexes ([04d70de](https://github.com/oxabl-project/oxabl/commit/04d70de485ec5367caeb3442eae858e21c56783a))
* **formatter:** stable output on bare CR and strings, property accessor indentation ([c4793ff](https://github.com/oxabl-project/oxabl/commit/c4793fff9494af8cf37623b00b134ce373318edf))
* **lint:** CL004 skips an optional RUN ... IN THIS-PROCEDURE NO-ERROR probe ([36c2e2c](https://github.com/oxabl-project/oxabl/commit/36c2e2c59f1a9cbf4b05247e5695b034e88a024f))
* **lint:** judge HD005 in an include by the roots of the same run ([2291b21](https://github.com/oxabl-project/oxabl/commit/2291b216ba8f57167689a59f8df8449a4ffe07c0))
* **lint:** read date constants as DATE, accept converted INITIAL constants, and place LINT0004 findings ([1baf226](https://github.com/oxabl-project/oxabl/commit/1baf226acce5ae3a89372a1b45835e3f28b9776b))
* **lsp:** replace a daemon of another build of the same version ([0285b5d](https://github.com/oxabl-project/oxabl/commit/0285b5d3d9ccff5e64d77956467e15691b3fcc6b))
* **parser:** a failed CREATE trigger block is parsed once and keeps its names ([900bd57](https://github.com/oxabl-project/oxabl/commit/900bd57e4b5fb98e18f860772cf944cd2706bc5b))
* **preprocessor:** end an include reference at the first } as the compiler does ([2072df5](https://github.com/oxabl-project/oxabl/commit/2072df58afae02cb78b1861afeeeda065d50ed7a))
* **scope:** the effects of a statement on an inherited buffer or temp-table are attributed ([c27d9e2](https://github.com/oxabl-project/oxabl/commit/c27d9e2c3663a7226f33bbc5ee92398a90f4a3dc))
* **semantic:** block definitions bind to the routine; record names need no schema ([c45acc6](https://github.com/oxabl-project/oxabl/commit/c45acc640dacda664d39c79cd2bf63d9eeee44d7))
* **semantic:** stop SEM0001 false duplicates ([619d300](https://github.com/oxabl-project/oxabl/commit/619d300863efacc54cdc85b36a4d853ec032beaf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.1.1 to 5.0.0
    * oxabl_lexer bumped from 2.0.3 to 2.0.4
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_workspace bumped from 3.6.2 to 3.7.0
    * oxabl_preprocessor bumped from 0.8.3 to 0.9.0
    * oxabl_semantic bumped from 5.2.0 to 6.0.0
    * oxabl_schema bumped from 0.5.0 to 0.6.0
    * oxabl_analyze bumped from 4.3.0 to 4.4.0
    * oxabl_pipeline bumped from 3.8.0 to 4.0.0
    * oxabl_lint bumped from 5.1.1 to 6.0.0
    * oxabl_lsp bumped from 3.3.0 to 3.4.0
    * oxabl_daemon bumped from 0.7.0 to 0.8.0
    * oxabl_build bumped from 0.8.2 to 0.9.0
    * oxabl_build_remote bumped from 0.2.12 to 0.2.13
    * oxabl_formatter bumped from 2.1.1 to 2.1.2
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.4.0 to 0.4.1
    * oxabl_analyze bumped from 4.3.0 to 4.4.0
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_schema bumped from 0.5.0 to 0.6.0
    * oxabl_workspace bumped from 3.6.2 to 3.7.0
    * oxabl_pipeline bumped from 3.8.0 to 4.0.0
    * oxabl_flow bumped from 0.4.1 to 0.5.0
    * oxabl_handles bumped from 0.2.10 to 0.3.0
    * oxabl_scope bumped from 0.2.10 to 0.3.0
    * oxabl_effects bumped from 0.3.8 to 0.3.9
    * oxabl_nulls bumped from 0.2.10 to 0.3.0
    * oxabl_index bumped from 5.3.0 to 6.0.0

## [5.9.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.8.0...oxabl-v5.9.0) (2026-11-23)


### Features

* **lsp:** answer workspace/symbol from the workspace index ([c7f8f90](https://github.com/oxabl-project/oxabl/commit/c7f8f90b7c6dd18b66fc29a0cd311dfe6181aae5))
* **lsp:** answer workspace/symbol from the workspace index ([c6680be](https://github.com/oxabl-project/oxabl/commit/c6680bed6ececab2739fbe4e673660fe5953078c)), closes [#406](https://github.com/oxabl-project/oxabl/issues/406)
* **lsp:** go to definition and document links ([9a89c3d](https://github.com/oxabl-project/oxabl/commit/9a89c3d344cee9ac558d7a9218565496066da4d0))
* **lsp:** go to definition and document links ([1df981d](https://github.com/oxabl-project/oxabl/commit/1df981dfba85c1ffadd26219b36e402a881ef6ca)), closes [#407](https://github.com/oxabl-project/oxabl/issues/407) [#408](https://github.com/oxabl-project/oxabl/issues/408)
* **lsp:** inspect the expanded compilation unit of a file ([faa7bf8](https://github.com/oxabl-project/oxabl/commit/faa7bf81431e7bf794510fa1e95c10bfc6d8c985))
* **lsp:** inspect the expanded compilation unit of a file ([57e65b6](https://github.com/oxabl-project/oxabl/commit/57e65b61801d9a25f57f30c516adf3a0e02f766c)), closes [#169](https://github.com/oxabl-project/oxabl/issues/169)
* **lsp:** select an includer context for an open include ([18a621e](https://github.com/oxabl-project/oxabl/commit/18a621eca5d4de5eb875f3214ae0f319f06f33cc))
* **lsp:** select an includer context for an open include ([99a3291](https://github.com/oxabl-project/oxabl/commit/99a3291874d6628bfe9ae96d234fe7f82543dc1f)), closes [#168](https://github.com/oxabl-project/oxabl/issues/168)
* **navigation:** go to procedures run in a persistent handle ([c401218](https://github.com/oxabl-project/oxabl/commit/c401218d08daa6576d9fbb3b2d31197b1ad8d20f))
* **navigation:** go to procedures run in a persistent handle ([44a774f](https://github.com/oxabl-project/oxabl/commit/44a774f24e062bab53a27e660b14bbe4a24cc83b))


### Bug Fixes

* **lsp:** definition of a LIKE field, and null answers through the proxy ([85351b7](https://github.com/oxabl-project/oxabl/commit/85351b77041175e8e00255116b1a12741d8d6f63))
* **lsp:** definition of a LIKE field, and null answers through the proxy ([1bfda41](https://github.com/oxabl-project/oxabl/commit/1bfda4148c8a121292be2d763523ac007ea19adb))
* **preprocessor:** long lines and runs of unclosed braces cost memory and time in line with the input ([322fc7b](https://github.com/oxabl-project/oxabl/commit/322fc7b9e4edfe2601d03060c3508b3b0e0eb81c))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.1.0 to 4.1.1
    * oxabl_lexer bumped from 2.0.2 to 2.0.3
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_workspace bumped from 3.6.1 to 3.6.2
    * oxabl_preprocessor bumped from 0.8.2 to 0.8.3
    * oxabl_semantic bumped from 5.1.0 to 5.2.0
    * oxabl_schema bumped from 0.4.7 to 0.5.0
    * oxabl_analyze bumped from 4.2.2 to 4.3.0
    * oxabl_pipeline bumped from 3.7.0 to 3.8.0
    * oxabl_lint bumped from 5.1.0 to 5.1.1
    * oxabl_lsp bumped from 3.2.0 to 3.3.0
    * oxabl_daemon bumped from 0.6.1 to 0.7.0
    * oxabl_build bumped from 0.8.1 to 0.8.2
    * oxabl_build_remote bumped from 0.2.11 to 0.2.12
    * oxabl_formatter bumped from 2.1.0 to 2.1.1
  * dev-dependencies
    * oxabl_analyze bumped from 4.2.2 to 4.3.0
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_schema bumped from 0.4.7 to 0.5.0
    * oxabl_workspace bumped from 3.6.1 to 3.6.2
    * oxabl_pipeline bumped from 3.7.0 to 3.8.0
    * oxabl_flow bumped from 0.4.0 to 0.4.1
    * oxabl_handles bumped from 0.2.9 to 0.2.10
    * oxabl_scope bumped from 0.2.9 to 0.2.10
    * oxabl_effects bumped from 0.3.7 to 0.3.8
    * oxabl_nulls bumped from 0.2.9 to 0.2.10
    * oxabl_index bumped from 5.2.1 to 5.3.0

## [5.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.7.1...oxabl-v5.8.0) (2026-11-20)


### Features

* ABL document outline, and no-setup defaults for the editor ([375b8c4](https://github.com/oxabl-project/oxabl/commit/375b8c4704d4de20e8104c188fb0b9b7d6f2f855))


### Bug Fixes

* **parser:** stop at a nesting and chain limit, and parse on a stack of known size ([7b741da](https://github.com/oxabl-project/oxabl/commit/7b741dae5637ba90408c8ac0a857464a5c44ee13))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.5 to 4.1.0
    * oxabl_lexer bumped from 2.0.1 to 2.0.2
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_workspace bumped from 3.6.0 to 3.6.1
    * oxabl_preprocessor bumped from 0.8.1 to 0.8.2
    * oxabl_semantic bumped from 5.0.5 to 5.1.0
    * oxabl_schema bumped from 0.4.6 to 0.4.7
    * oxabl_analyze bumped from 4.2.1 to 4.2.2
    * oxabl_pipeline bumped from 3.6.1 to 3.7.0
    * oxabl_lint bumped from 5.0.5 to 5.1.0
    * oxabl_lsp bumped from 3.1.6 to 3.2.0
    * oxabl_daemon bumped from 0.6.0 to 0.6.1
    * oxabl_build bumped from 0.8.0 to 0.8.1
    * oxabl_build_remote bumped from 0.2.10 to 0.2.11
    * oxabl_formatter bumped from 2.0.8 to 2.1.0
  * dev-dependencies
    * oxabl_analyze bumped from 4.2.1 to 4.2.2
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_schema bumped from 0.4.6 to 0.4.7
    * oxabl_workspace bumped from 3.6.0 to 3.6.1
    * oxabl_pipeline bumped from 3.6.1 to 3.7.0
    * oxabl_flow bumped from 0.3.8 to 0.4.0
    * oxabl_handles bumped from 0.2.8 to 0.2.9
    * oxabl_scope bumped from 0.2.8 to 0.2.9
    * oxabl_effects bumped from 0.3.6 to 0.3.7
    * oxabl_nulls bumped from 0.2.8 to 0.2.9
    * oxabl_index bumped from 5.2.0 to 5.2.1

## [5.7.1](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.7.0...oxabl-v5.7.1) (2026-11-18)


### Bug Fixes

* **daemon:** replace a daemon that outlived an upgrade ([d556c51](https://github.com/oxabl-project/oxabl/commit/d556c516cb2146066d3e557c89ac34cf1e19b1aa))
* **daemon:** the editor replaces a daemon that outlived an upgrade ([a87fc8e](https://github.com/oxabl-project/oxabl/commit/a87fc8e764a37f7db9fe09b6b8fdae1ba7eaaced))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_lsp bumped from 3.1.5 to 3.1.6
    * oxabl_daemon bumped from 0.5.10 to 0.6.0
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.3.0 to 0.4.0

## [5.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.6.0...oxabl-v5.7.0) (2026-11-18)


### Features

* **build:** own the r-code beside the sources with a manifest ([d72c57b](https://github.com/oxabl-project/oxabl/commit/d72c57b2c4421c8f806c31505514c64b85269933))
* **build:** own the r-code beside the sources with a manifest ([1fb37fc](https://github.com/oxabl-project/oxabl/commit/1fb37fce8218a116ad360ff3595af696bb0d39e8))
* **build:** r-code beside the source with [build].rcode = "beside-source" ([c4c88a7](https://github.com/oxabl-project/oxabl/commit/c4c88a7de0162dcf0a9fd792f699405125a2aa9d))
* **build:** r-code beside the source with [build].rcode = "beside-source" ([e317d75](https://github.com/oxabl-project/oxabl/commit/e317d758247fceab45b13d82891f9025b6d7bb04))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.4 to 4.0.5
    * oxabl_workspace bumped from 3.5.0 to 3.6.0
    * oxabl_preprocessor bumped from 0.8.0 to 0.8.1
    * oxabl_semantic bumped from 5.0.4 to 5.0.5
    * oxabl_schema bumped from 0.4.5 to 0.4.6
    * oxabl_analyze bumped from 4.2.0 to 4.2.1
    * oxabl_pipeline bumped from 3.6.0 to 3.6.1
    * oxabl_lint bumped from 5.0.4 to 5.0.5
    * oxabl_lsp bumped from 3.1.4 to 3.1.5
    * oxabl_daemon bumped from 0.5.9 to 0.5.10
    * oxabl_build bumped from 0.7.0 to 0.8.0
    * oxabl_build_remote bumped from 0.2.9 to 0.2.10
    * oxabl_formatter bumped from 2.0.7 to 2.0.8
  * dev-dependencies
    * oxabl_analyze bumped from 4.2.0 to 4.2.1
    * oxabl_schema bumped from 0.4.5 to 0.4.6
    * oxabl_workspace bumped from 3.5.0 to 3.6.0
    * oxabl_pipeline bumped from 3.6.0 to 3.6.1
    * oxabl_flow bumped from 0.3.7 to 0.3.8
    * oxabl_handles bumped from 0.2.7 to 0.2.8
    * oxabl_scope bumped from 0.2.7 to 0.2.8
    * oxabl_effects bumped from 0.3.5 to 0.3.6
    * oxabl_nulls bumped from 0.2.7 to 0.2.8
    * oxabl_index bumped from 5.1.0 to 5.2.0

## [5.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.5.0...oxabl-v5.6.0) (2026-11-17)


### Features

* **build:** key units that use classes under per-directory PROPATHs ([f17685f](https://github.com/oxabl-project/oxabl/commit/f17685fb429585f7d7182b3cf5b65eb7f9b206b5))


### Bug Fixes

* **pipeline:** a name written as x:member in a skipped branch is a variable when one comes before it ([62d447a](https://github.com/oxabl-project/oxabl/commit/62d447a57952e7f302c0f051667f06905ce27c36))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 4.1.0 to 4.2.0
    * oxabl_pipeline bumped from 3.5.0 to 3.6.0
    * oxabl_lsp bumped from 3.1.3 to 3.1.4
    * oxabl_daemon bumped from 0.5.8 to 0.5.9
    * oxabl_build bumped from 0.6.0 to 0.7.0
    * oxabl_build_remote bumped from 0.2.8 to 0.2.9
  * dev-dependencies
    * oxabl_analyze bumped from 4.1.0 to 4.2.0
    * oxabl_pipeline bumped from 3.5.0 to 3.6.0

## [5.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.4.0...oxabl-v5.5.0) (2026-11-17)


### Features

* **build:** write a .gitignore into the directory that holds oxabl's output ([35150ca](https://github.com/oxabl-project/oxabl/commit/35150ca43b1a13855b2d2dc80825b3fa0a5d313a))
* onboarding polish: a .gitignore of oxabl's own, a first-build tooltip, notices once per workspace ([d6f7c24](https://github.com/oxabl-project/oxabl/commit/d6f7c242d7bd7c843fbe555883f060f9b3206eed))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_build bumped from 0.5.0 to 0.6.0
    * oxabl_build_remote bumped from 0.2.7 to 0.2.8

## [5.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.3.2...oxabl-v5.4.0) (2026-11-16)


### Features

* **build:** report how each class name resolves under per-directory PROPATHs ([3d96f1c](https://github.com/oxabl-project/oxabl/commit/3d96f1c262f17978a2273cf7f76f98bdd334b0a7))
* **build:** report how each class name resolves under per-directory PROPATHs ([171d2b0](https://github.com/oxabl-project/oxabl/commit/171d2b065ce539494abb252c78aac250a90c3b72))


### Bug Fixes

* **build:** report compiler warnings that have no position ([fbdbddc](https://github.com/oxabl-project/oxabl/commit/fbdbddc1f322da9bb0369644bd809c727a231689))
* **build:** report compiler warnings that have no position ([07daeae](https://github.com/oxabl-project/oxabl/commit/07daeaeec05176b50681a4f8c57e77d8b32ac944))
* **build:** resolve includes of a class from its package root, as the compiler does ([954ce9c](https://github.com/oxabl-project/oxabl/commit/954ce9c1fb6d893eae9859fa15eb5f4663d9667d))
* **build:** resolve includes of a class from its package root, as the compiler does ([c95549f](https://github.com/oxabl-project/oxabl/commit/c95549f2a5e5418bc69585fcae56c02b07a3ec8d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.3 to 4.0.4
    * oxabl_preprocessor bumped from 0.7.6 to 0.8.0
    * oxabl_semantic bumped from 5.0.3 to 5.0.4
    * oxabl_analyze bumped from 4.0.4 to 4.1.0
    * oxabl_pipeline bumped from 3.4.2 to 3.5.0
    * oxabl_lint bumped from 5.0.3 to 5.0.4
    * oxabl_lsp bumped from 3.1.2 to 3.1.3
    * oxabl_daemon bumped from 0.5.7 to 0.5.8
    * oxabl_build bumped from 0.4.2 to 0.5.0
    * oxabl_build_remote bumped from 0.2.6 to 0.2.7
    * oxabl_formatter bumped from 2.0.6 to 2.0.7
  * dev-dependencies
    * oxabl_analyze bumped from 4.0.4 to 4.1.0
    * oxabl_pipeline bumped from 3.4.2 to 3.5.0
    * oxabl_flow bumped from 0.3.6 to 0.3.7
    * oxabl_handles bumped from 0.2.6 to 0.2.7
    * oxabl_scope bumped from 0.2.6 to 0.2.7
    * oxabl_effects bumped from 0.3.4 to 0.3.5
    * oxabl_nulls bumped from 0.2.6 to 0.2.7
    * oxabl_index bumped from 5.0.3 to 5.1.0

## [5.3.2](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.3.1...oxabl-v5.3.2) (2026-11-16)


### Bug Fixes

* **build:** build code bases with a PROPATH per directory ([f2fd40a](https://github.com/oxabl-project/oxabl/commit/f2fd40a2df6f25b9b87e87dfe3b80d2059b43bbd))
* **build:** give procedures of one name in different directories their own outputs ([15f6cea](https://github.com/oxabl-project/oxabl/commit/15f6cea51b8548a933271610dcdabf04106b892c))
* **build:** leave the trigger directory out of the compile key ([44a5782](https://github.com/oxabl-project/oxabl/commit/44a5782fd9edc4a018a435f5140bce04e9a4235b))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_build bumped from 0.4.1 to 0.4.2
    * oxabl_build_remote bumped from 0.2.5 to 0.2.6

## [5.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.3.0...oxabl-v5.3.1) (2026-11-16)


### Bug Fixes

* **build:** read a text XREF in any code page ([e793c36](https://github.com/oxabl-project/oxabl/commit/e793c36bc5a255187a89ebd54c2b7308c2736cc9))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_build bumped from 0.4.0 to 0.4.1
    * oxabl_build_remote bumped from 0.2.4 to 0.2.5

## [5.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.2.0...oxabl-v5.3.0) (2026-11-13)


### Features

* **build:** bind verification to the cache mode and pace schema checks by a time budget ([642c8ce](https://github.com/oxabl-project/oxabl/commit/642c8ce19cd43a2aa336bf61e88ef1d20244e268))
* **build:** bind verification to the cache mode and pace V2 by a time budget ([1ef6165](https://github.com/oxabl-project/oxabl/commit/1ef616561087ca27bdd69de0408313cd154745de))
* **build:** read the private XREF in its text form ([6e9c6a8](https://github.com/oxabl-project/oxabl/commit/6e9c6a8e623dae08ac266e640f2abe47f264d163))
* **build:** read the private XREF in its text form ([988d3cb](https://github.com/oxabl-project/oxabl/commit/988d3cb50b600a6f97b236d576a6065efa10a0ef))
* **build:** skip schema imaging when a raw digest shows no change ([85e8b1b](https://github.com/oxabl-project/oxabl/commit/85e8b1b66071a6a2698f86f3e4aa5e899c3f8cc1))
* **build:** skip schema imaging when a raw digest shows no change ([8180ffb](https://github.com/oxabl-project/oxabl/commit/8180ffb428152d2ecf2e655e356edb0c57e96b0a))


### Bug Fixes

* **build:** cover the system tables a unit can read in the schema identity ([05bc807](https://github.com/oxabl-project/oxabl/commit/05bc8071714edbbfe59ca232c80914802a59d694))
* **build:** cover the system tables a unit can read in the schema identity ([58dafa2](https://github.com/oxabl-project/oxabl/commit/58dafa22ecc066498a39e34a33d4c41ef58bd57d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.2 to 4.0.3
    * oxabl_workspace bumped from 3.4.0 to 3.5.0
    * oxabl_preprocessor bumped from 0.7.5 to 0.7.6
    * oxabl_semantic bumped from 5.0.2 to 5.0.3
    * oxabl_schema bumped from 0.4.4 to 0.4.5
    * oxabl_analyze bumped from 4.0.3 to 4.0.4
    * oxabl_pipeline bumped from 3.4.1 to 3.4.2
    * oxabl_lint bumped from 5.0.2 to 5.0.3
    * oxabl_lsp bumped from 3.1.1 to 3.1.2
    * oxabl_daemon bumped from 0.5.6 to 0.5.7
    * oxabl_build bumped from 0.3.0 to 0.4.0
    * oxabl_build_remote bumped from 0.2.3 to 0.2.4
    * oxabl_formatter bumped from 2.0.5 to 2.0.6
  * dev-dependencies
    * oxabl_analyze bumped from 4.0.3 to 4.0.4
    * oxabl_schema bumped from 0.4.4 to 0.4.5
    * oxabl_workspace bumped from 3.4.0 to 3.5.0
    * oxabl_pipeline bumped from 3.4.1 to 3.4.2
    * oxabl_flow bumped from 0.3.5 to 0.3.6
    * oxabl_handles bumped from 0.2.5 to 0.2.6
    * oxabl_scope bumped from 0.2.5 to 0.2.6
    * oxabl_effects bumped from 0.3.3 to 0.3.4
    * oxabl_nulls bumped from 0.2.5 to 0.2.6
    * oxabl_index bumped from 5.0.2 to 5.0.3

## [5.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.1.0...oxabl-v5.2.0) (2026-11-12)


### Features

* **build:** add --yield so a newer build can stop an editor's build ([863d5a7](https://github.com/oxabl-project/oxabl/commit/863d5a71bf8342647b3220ced38a4d987ca3bc99))
* **cli:** add oxabl self-update behind the self-update feature ([2e8ec18](https://github.com/oxabl-project/oxabl/commit/2e8ec180c759ca26d3cd3440af341a63316259e5))
* **cli:** add scripts/install.sh for the static Linux binary ([26d9732](https://github.com/oxabl-project/oxabl/commit/26d973264168e2c77e0444b9c8170f212144cc66))
* **cli:** install script, self-update and build --yield ([d3dbc2e](https://github.com/oxabl-project/oxabl/commit/d3dbc2e667c41f09020c606a90253f618afdb07a))


### Bug Fixes

* **cli:** treat a next-check stamp more than a day ahead as due ([cce7346](https://github.com/oxabl-project/oxabl/commit/cce734606476e1c7107557b8203d3aa4f2324bf1))
* **preprocessor:** stop expanding at a limit of 32 MiB per file ([958fe45](https://github.com/oxabl-project/oxabl/commit/958fe45edf0555ea774c125e949af5c34b30263a))
* **preprocessor:** stop expanding at a limit of 32 MiB per file ([fbbe2ec](https://github.com/oxabl-project/oxabl/commit/fbbe2ec08e8e7b1e89c145052acea0edc25f186f)), closes [#337](https://github.com/oxabl-project/oxabl/issues/337)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.1 to 4.0.2
    * oxabl_preprocessor bumped from 0.7.4 to 0.7.5
    * oxabl_semantic bumped from 5.0.1 to 5.0.2
    * oxabl_analyze bumped from 4.0.2 to 4.0.3
    * oxabl_pipeline bumped from 3.4.0 to 3.4.1
    * oxabl_lint bumped from 5.0.1 to 5.0.2
    * oxabl_lsp bumped from 3.1.0 to 3.1.1
    * oxabl_daemon bumped from 0.5.5 to 0.5.6
    * oxabl_build bumped from 0.2.2 to 0.3.0
    * oxabl_build_remote bumped from 0.2.2 to 0.2.3
    * oxabl_formatter bumped from 2.0.4 to 2.0.5
  * dev-dependencies
    * oxabl_analyze bumped from 4.0.2 to 4.0.3
    * oxabl_pipeline bumped from 3.4.0 to 3.4.1
    * oxabl_flow bumped from 0.3.4 to 0.3.5
    * oxabl_handles bumped from 0.2.4 to 0.2.5
    * oxabl_scope bumped from 0.2.4 to 0.2.5
    * oxabl_effects bumped from 0.3.2 to 0.3.3
    * oxabl_nulls bumped from 0.2.4 to 0.2.5
    * oxabl_index bumped from 5.0.1 to 5.0.2

## [5.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v5.0.0...oxabl-v5.1.0) (2026-11-11)


### Features

* **config:** turn diagnostics and formatting on or off in [workspace.features] ([5f9d715](https://github.com/oxabl-project/oxabl/commit/5f9d715a394471319298f6895077ba9179d408c1))
* **config:** turn diagnostics and formatting on or off in [workspace.features] ([55e57ec](https://github.com/oxabl-project/oxabl/commit/55e57ecef9141909908b7416593d21b983f70932))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 4.0.0 to 4.0.1
    * oxabl_workspace bumped from 3.3.0 to 3.4.0
    * oxabl_preprocessor bumped from 0.7.3 to 0.7.4
    * oxabl_semantic bumped from 5.0.0 to 5.0.1
    * oxabl_schema bumped from 0.4.3 to 0.4.4
    * oxabl_analyze bumped from 4.0.1 to 4.0.2
    * oxabl_pipeline bumped from 3.3.1 to 3.4.0
    * oxabl_lint bumped from 5.0.0 to 5.0.1
    * oxabl_lsp bumped from 3.0.4 to 3.1.0
    * oxabl_daemon bumped from 0.5.4 to 0.5.5
    * oxabl_build bumped from 0.2.1 to 0.2.2
    * oxabl_build_remote bumped from 0.2.1 to 0.2.2
    * oxabl_formatter bumped from 2.0.3 to 2.0.4
  * dev-dependencies
    * oxabl_analyze bumped from 4.0.1 to 4.0.2
    * oxabl_schema bumped from 0.4.3 to 0.4.4
    * oxabl_workspace bumped from 3.3.0 to 3.4.0
    * oxabl_pipeline bumped from 3.3.1 to 3.4.0
    * oxabl_flow bumped from 0.3.3 to 0.3.4
    * oxabl_handles bumped from 0.2.3 to 0.2.4
    * oxabl_scope bumped from 0.2.3 to 0.2.4
    * oxabl_effects bumped from 0.3.1 to 0.3.2
    * oxabl_nulls bumped from 0.2.3 to 0.2.4
    * oxabl_index bumped from 5.0.0 to 5.0.1

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v4.0.0...oxabl-v5.0.0) (2026-11-10)


### ⚠ BREAKING CHANGES

* **semantic:** an inherited buffer reads its table and statements resolve inherited records

### Bug Fixes

* **build:** show the skips that need no environment in a plan without --probe ([dcb376c](https://github.com/oxabl-project/oxabl/commit/dcb376c09dc449529303c8d9a28defd4839c8ba8))
* **semantic:** an inherited buffer reads its table and statements resolve inherited records ([aeaa593](https://github.com/oxabl-project/oxabl/commit/aeaa59328fa762e0246b3df03787e961f0f74749))


### Performance Improvements

* **build:** keep store writes and cache copies off the dispatch thread ([dd1a048](https://github.com/oxabl-project/oxabl/commit/dd1a0484d181ffcd0b696b92f684b67e00626edf))
* **build:** share the $DLC hash phase across the workers and time the setup phases ([8863457](https://github.com/oxabl-project/oxabl/commit/88634579a50f54dd0256ff876f47b998c86bd678))
* **build:** share the $DLC hash phase across the workers; the plan without --probe shows path-only skips ([020b852](https://github.com/oxabl-project/oxabl/commit/020b8522af5b166c116bb4b5a330c67f93db2d6a))
* **build:** store writes and cache uploads leave the coordinator thread ([b2717a2](https://github.com/oxabl-project/oxabl/commit/b2717a2f68d5a45276a178bdc01a1a57526cdee9))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_semantic bumped from 4.0.0 to 5.0.0
    * oxabl_analyze bumped from 4.0.0 to 4.0.1
    * oxabl_pipeline bumped from 3.3.0 to 3.3.1
    * oxabl_lint bumped from 4.0.0 to 5.0.0
    * oxabl_lsp bumped from 3.0.3 to 3.0.4
    * oxabl_daemon bumped from 0.5.3 to 0.5.4
    * oxabl_build bumped from 0.2.0 to 0.2.1
    * oxabl_build_remote bumped from 0.2.0 to 0.2.1
  * dev-dependencies
    * oxabl_analyze bumped from 4.0.0 to 4.0.1
    * oxabl_pipeline bumped from 3.3.0 to 3.3.1
    * oxabl_effects bumped from 0.3.0 to 0.3.1
    * oxabl_index bumped from 4.0.0 to 5.0.0

## [4.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v3.0.2...oxabl-v4.0.0) (2026-11-06)


### ⚠ BREAKING CHANGES

* **index:** inherited data members are in scope in a subclass

### Features

* **build-remote:** add the remote cache of oxabl build behind the remote-cache feature ([08d47d4](https://github.com/oxabl-project/oxabl/commit/08d47d4da400855284038dc04e4cc4e0b0a478ae))
* **build:** add compile keys, keyability and keys in oxabl build --plan --probe ([09c3c11](https://github.com/oxabl-project/oxabl/commit/09c3c114819cce5e45082aaf29722c4e7eeeeea0))
* **build:** add oxabl build --plan --since, --json and the plan parity script ([2aaff6b](https://github.com/oxabl-project/oxabl/commit/2aaff6b51858513cd597a2440ad707afa8eb488f))
* **build:** an observed closure holds every workspace class and compiles after the class units ([2f77a74](https://github.com/oxabl-project/oxabl/commit/2f77a7416babe4e17716a1980678d1529fb31725))
* **build:** AVM worker pool, worker protocol and oxabl build --probe ([4b7ad93](https://github.com/oxabl-project/oxabl/commit/4b7ad93710b546e55c4b7c47c81ca15940cc7c05))
* **build:** compile keys, keyability and keys in oxabl build --plan --probe ([00ccdee](https://github.com/oxabl-project/oxabl/commit/00ccdee0a3985b9cb83dd486bdf1f3095fad08b6))
* **build:** compile units in dependency order with oxabl build ([5e41320](https://github.com/oxabl-project/oxabl/commit/5e41320e59d6914b6f16c96276f59f323698464f))
* **build:** compile units in dependency order with oxabl build ([7252935](https://github.com/oxabl-project/oxabl/commit/7252935c559d34df6403d260e6c3d32f1726791f))
* **build:** config overlay, effective config, and the wrapper guide ([df21e74](https://github.com/oxabl-project/oxabl/commit/df21e74656c08b87ee18828621f65e49e435b5f1))
* **build:** fetch from and push to an oxabl-cache server ([9bcd642](https://github.com/oxabl-project/oxabl/commit/9bcd6425c519d6e9e3ce94075b9ad5fcc4f24494))
* **build:** graph store, incremental refresh and oxabl build --plan ([50d3004](https://github.com/oxabl-project/oxabl/commit/50d3004216da610003c27a3a1430bdb97fdfcbe3))
* **build:** key a unit that oxabl cannot read by the closure its compiler read ([680c8f9](https://github.com/oxabl-project/oxabl/commit/680c8f908ed3c731139698dc277e58ee0f553835))
* **build:** key a unit that oxabl cannot read by the closure its compiler read ([43e7178](https://github.com/oxabl-project/oxabl/commit/43e71787e57665d850a43173fc3274c9ad724104))
* **build:** merge an overlay over oxabl.toml and print the effective configuration ([5d26d87](https://github.com/oxabl-project/oxabl/commit/5d26d877d70be0423690310fa05442d8405367f3))
* **build:** oxabl build --plan --since, --json and a parity script ([80e7008](https://github.com/oxabl-project/oxabl/commit/80e7008f4cc3199fe36ffc68b469b4543a170664))
* **build:** verify compile results and cache them in a local cache ([f87a7b0](https://github.com/oxabl-project/oxabl/commit/f87a7b04a2784c79dc74f621e993b3ec49b10f06))
* **build:** verify compile results and cache them in a local cache ([61ba98e](https://github.com/oxabl-project/oxabl/commit/61ba98e6b856bdc08bb5814bf09c090a9ca15010))
* **cli:** add oxabl build --plan [--files] ([68bb264](https://github.com/oxabl-project/oxabl/commit/68bb264cfbafb25780e96dc6d56c81ef424b117c))
* **cli:** add oxabl build --probe ([bb6fcf5](https://github.com/oxabl-project/oxabl/commit/bb6fcf5382c21a6f290702a0bfdd248aa251fc49))
* **cli:** list oxabl build in --help ([fbd38d4](https://github.com/oxabl-project/oxabl/commit/fbd38d488d7a863bbc3b9e15adcc8c8fda05a262))


### Bug Fixes

* **build:** a &gt; inside an XREF-XML attribute value does not end the element ([3874bf3](https://github.com/oxabl-project/oxabl/commit/3874bf3db908cfc82ee636f45e189dfd03fae130))
* **build:** a &gt; inside an XREF-XML attribute value does not end the element ([ae5fbe6](https://github.com/oxabl-project/oxabl/commit/ae5fbe65ca2a05e99e4fc441d11a8a8dbd6385e5))
* **build:** a slow install never loses the answers of a remote fetch ([09e3c58](https://github.com/oxabl-project/oxabl/commit/09e3c58a0c86756f34a4bb4a6d2161be64d3b4c2))
* **build:** a slow install never loses the answers of a remote fetch ([5513406](https://github.com/oxabl-project/oxabl/commit/5513406f15845f71830b324d0da7ba97dd1fa31c))
* **build:** compile every unit that has no result when a build follows a plan ([ad1c3c4](https://github.com/oxabl-project/oxabl/commit/ad1c3c42e2c73fd071b86f0753b519938c344d3d))
* **build:** derive the class name of a unit from its compile name ([e8326a3](https://github.com/oxabl-project/oxabl/commit/e8326a39bef776ea6c669ed7beedddea17d162dd))
* **build:** encrypted source never gets an observed closure ([896562f](https://github.com/oxabl-project/oxabl/commit/896562fc9ddb1b0b92fe64c13e40694515af4c2f))
* **build:** encrypted source never gets an observed closure ([7dc9c5d](https://github.com/oxabl-project/oxabl/commit/7dc9c5ddddc1e0cce7c22f4b8b372b3cd1ba11e8))
* **build:** find a class statement after a preprocessor directive ([5d177f5](https://github.com/oxabl-project/oxabl/commit/5d177f57f3bd1973fa1b1b0121daf831310adeb4))
* **build:** find a class statement after a preprocessor directive ([0eb583b](https://github.com/oxabl-project/oxabl/commit/0eb583b0083653fc0495acc7b8e068272926a8a8)), closes [#286](https://github.com/oxabl-project/oxabl/issues/286)
* **build:** hand out no job while a completion is unhandled, and queue jobs that become ready together at once ([60a95ae](https://github.com/oxabl-project/oxabl/commit/60a95ae8188a1f7427d1f36634060b451a9b31b1))
* **build:** hash the running executable into the analysis identity ([805e34f](https://github.com/oxabl-project/oxabl/commit/805e34f0e5bdc8f5aa7931b08e2c0eb0876237d4))
* **build:** hash the running executable into the analysis identity ([5e5ad60](https://github.com/oxabl-project/oxabl/commit/5e5ad60ffff860ff10ce08eb46f74fc67fa8dfbf))
* **build:** judge an include in its includer's context for K1 ([4e38a81](https://github.com/oxabl-project/oxabl/commit/4e38a81644610c34171701ce27aa9517c7435cc9))
* **build:** keep the dot of the stage path for XREF files and give every failed unit a reason ([92d1ec6](https://github.com/oxabl-project/oxabl/commit/92d1ec63a52f48eaec1a76ec5147ec96ca2488d9))
* **build:** queue the ready jobs before any worker can take one ([59b349b](https://github.com/oxabl-project/oxabl/commit/59b349b08197fd39c644f9a9e1d956dd60136475))
* **build:** report keys the remote client left without an answer ([8341645](https://github.com/oxabl-project/oxabl/commit/834164579efed04cf38f92df78d4f37dce5b1426))
* **build:** take a class name from its compile name when the CLASS statement does not spell it ([1e709e6](https://github.com/oxabl-project/oxabl/commit/1e709e6ab0afaac39032021ec77817c972556c13))
* **cli:** check --include-findings prints include paths like every other path ([a8cd082](https://github.com/oxabl-project/oxabl/commit/a8cd082cd86e94db51ce97240d09ae243a107047))
* **cli:** drop internal requirement tags from help and schema text ([f1d1dfc](https://github.com/oxabl-project/oxabl/commit/f1d1dfc6d93c4543f8da31cf3d5c7278bba7515a))
* **cli:** format refuses an oxabl.toml it cannot use ([fb1a2c5](https://github.com/oxabl-project/oxabl/commit/fb1a2c571edb5d4a1d144c7437a4dfdcb0951d8b))
* **cli:** oxabl --version prints the crate version ([cfe6c14](https://github.com/oxabl-project/oxabl/commit/cfe6c147463a9185e7f4bdb2f0f7b4c015563aa4))
* **cli:** rank tied conformance error patterns by text ([fb695c7](https://github.com/oxabl-project/oxabl/commit/fb695c7e914373034c3e700e082124e4818e2af8))
* **cli:** the schema lists every encoding the binary accepts ([791ada6](https://github.com/oxabl-project/oxabl/commit/791ada6192e3db1e11269985e08402efba2b808b))
* **cli:** user-facing gaps found while writing the user docs ([d34d5e7](https://github.com/oxabl-project/oxabl/commit/d34d5e790391fddecf68ced90ba79edd8c20e432))
* **cli:** words the formatter expands or inserts keep the case of the surrounding keywords under Preserve ([049abfe](https://github.com/oxabl-project/oxabl/commit/049abfe176da0ff00cc20c70d4d2c97e879d937e))
* **index:** inherited data members are in scope in a subclass ([fde4113](https://github.com/oxabl-project/oxabl/commit/fde41134d4d4cfd7f2d6a8e70f00bbe759146d70))
* **lint:** unknown-table-or-field describes what it reports ([c8198ef](https://github.com/oxabl-project/oxabl/commit/c8198ef126b7c50e86e50e1f8ec0452be1c1ed47))
* **parser:** accept WHILE before the counting loop, and {&name } ([f593e2d](https://github.com/oxabl-project/oxabl/commit/f593e2db26f11b35dc908188246fecc5f29d8e41))
* **parser:** accept WHILE before the counting loop, and {&name } ([d7b7e82](https://github.com/oxabl-project/oxabl/commit/d7b7e82ebc129d1e4129ef0b18d90a64fedce21f)), closes [#260](https://github.com/oxabl-project/oxabl/issues/260)
* **preprocessor:** split include arguments into words as the compiler does ([6911c59](https://github.com/oxabl-project/oxabl/commit/6911c5965084a74cbdafa59d9ffe7bcda686a6a8))
* **preprocessor:** split include arguments into words as the compiler does ([bdff1d7](https://github.com/oxabl-project/oxabl/commit/bdff1d79c22cf396b39ed07b76f3d6ce670e6544)), closes [#285](https://github.com/oxabl-project/oxabl/issues/285)


### Performance Improvements

* **build:** promote fetched sets in batches and fill the local cache off the fetch thread ([1c772f3](https://github.com/oxabl-project/oxabl/commit/1c772f3ccf8690eaa34e3c1ae61746da09be1b1f))
* **build:** promote fetched sets in batches and fill the local cache off the fetch thread ([0d544a3](https://github.com/oxabl-project/oxabl/commit/0d544a3fe084e82addfd9c8ec2fc9a1b304438b9))
* **cli:** run format and conformance on all cores ([37d4a55](https://github.com/oxabl-project/oxabl/commit/37d4a55361fe400c569e9d7573b13273e4a1605f))
* **cli:** run format and conformance on all cores ([d195735](https://github.com/oxabl-project/oxabl/commit/d195735f6d30e52be7ebd8f806697f52d228f24c))
* **cli:** use jemalloc as the oxabl binary's allocator ([b7f598e](https://github.com/oxabl-project/oxabl/commit/b7f598ef6264d3ec157f24e2201a209e6fddf02b))
* **cli:** use jemalloc as the oxabl binary's allocator ([f7e2cf8](https://github.com/oxabl-project/oxabl/commit/f7e2cf8885f4460ad066c7331d53060ad649db54))
* **pipeline:** build TX004's workspace summaries on all cores ([75d9f8e](https://github.com/oxabl-project/oxabl/commit/75d9f8e1bc29a50364db54900c7161e53680dcb6))
* **pipeline:** build TX004's workspace summaries on all cores ([f289387](https://github.com/oxabl-project/oxabl/commit/f289387b593c36806a16f7c546e96b2237e974aa))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 3.0.2 to 4.0.0
    * oxabl_lexer bumped from 2.0.0 to 2.0.1
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_workspace bumped from 3.2.0 to 3.3.0
    * oxabl_preprocessor bumped from 0.7.2 to 0.7.3
    * oxabl_semantic bumped from 3.0.2 to 4.0.0
    * oxabl_schema bumped from 0.4.2 to 0.4.3
    * oxabl_analyze bumped from 3.0.2 to 4.0.0
    * oxabl_pipeline bumped from 3.2.0 to 3.3.0
    * oxabl_lint bumped from 3.0.2 to 4.0.0
    * oxabl_lsp bumped from 3.0.2 to 3.0.3
    * oxabl_daemon bumped from 0.5.2 to 0.5.3
    * oxabl_build bumped from 0.1.0 to 0.2.0
    * oxabl_build_remote bumped from 0.1.0 to 0.2.0
    * oxabl_formatter bumped from 2.0.2 to 2.0.3
    * oxabl_style bumped from 0.2.0 to 0.2.1
  * dev-dependencies
    * oxabl_analyze bumped from 3.0.2 to 4.0.0
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_schema bumped from 0.4.2 to 0.4.3
    * oxabl_workspace bumped from 3.2.0 to 3.3.0
    * oxabl_pipeline bumped from 3.2.0 to 3.3.0
    * oxabl_flow bumped from 0.3.2 to 0.3.3
    * oxabl_handles bumped from 0.2.2 to 0.2.3
    * oxabl_scope bumped from 0.2.2 to 0.2.3
    * oxabl_effects bumped from 0.2.2 to 0.3.0
    * oxabl_nulls bumped from 0.2.2 to 0.2.3
    * oxabl_index bumped from 3.1.0 to 4.0.0

## [3.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl-v3.0.1...oxabl-v3.0.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 3.0.1 to 3.0.2
    * oxabl_workspace bumped from 3.1.0 to 3.2.0
    * oxabl_preprocessor bumped from 0.7.1 to 0.7.2
    * oxabl_semantic bumped from 3.0.1 to 3.0.2
    * oxabl_schema bumped from 0.4.1 to 0.4.2
    * oxabl_analyze bumped from 3.0.1 to 3.0.2
    * oxabl_pipeline bumped from 3.1.0 to 3.2.0
    * oxabl_lint bumped from 3.0.1 to 3.0.2
    * oxabl_lsp bumped from 3.0.1 to 3.0.2
    * oxabl_daemon bumped from 0.5.1 to 0.5.2
    * oxabl_formatter bumped from 2.0.1 to 2.0.2
  * dev-dependencies
    * oxabl_analyze bumped from 3.0.1 to 3.0.2
    * oxabl_schema bumped from 0.4.1 to 0.4.2
    * oxabl_workspace bumped from 3.1.0 to 3.2.0
    * oxabl_pipeline bumped from 3.1.0 to 3.2.0
    * oxabl_flow bumped from 0.3.1 to 0.3.2
    * oxabl_handles bumped from 0.2.1 to 0.2.2
    * oxabl_scope bumped from 0.2.1 to 0.2.2
    * oxabl_effects bumped from 0.2.1 to 0.2.2
    * oxabl_nulls bumped from 0.2.1 to 0.2.2
    * oxabl_index bumped from 3.0.1 to 3.1.0

## [3.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl-v3.0.0...oxabl-v3.0.1) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 3.0.0 to 3.0.1
    * oxabl_workspace bumped from 3.0.0 to 3.1.0
    * oxabl_preprocessor bumped from 0.7.0 to 0.7.1
    * oxabl_semantic bumped from 3.0.0 to 3.0.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1
    * oxabl_analyze bumped from 3.0.0 to 3.0.1
    * oxabl_pipeline bumped from 3.0.0 to 3.1.0
    * oxabl_lint bumped from 3.0.0 to 3.0.1
    * oxabl_lsp bumped from 3.0.0 to 3.0.1
    * oxabl_daemon bumped from 0.5.0 to 0.5.1
    * oxabl_formatter bumped from 2.0.0 to 2.0.1
  * dev-dependencies
    * oxabl_analyze bumped from 3.0.0 to 3.0.1
    * oxabl_schema bumped from 0.4.0 to 0.4.1
    * oxabl_workspace bumped from 3.0.0 to 3.1.0
    * oxabl_pipeline bumped from 3.0.0 to 3.1.0
    * oxabl_flow bumped from 0.3.0 to 0.3.1
    * oxabl_handles bumped from 0.2.0 to 0.2.1
    * oxabl_scope bumped from 0.2.0 to 0.2.1
    * oxabl_effects bumped from 0.2.0 to 0.2.1
    * oxabl_nulls bumped from 0.2.0 to 0.2.1
    * oxabl_index bumped from 3.0.0 to 3.0.1

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v2.0.0...oxabl-v3.0.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **analysis:** oxabl_lint::RunShared now has a lifetime parameter so it can borrow a callee summary provider. Types that store RunShared must supply that lifetime.
* **parser:** StatementKind has new Enable, Disable, Hide and View variants; those statements no longer parse to Skipped.
* **parser:** StatementKind has new Form and DefineWidget variants and SymbolKind has a new Widget variant; FORM and static widget definitions no longer parse to Skipped.
* **workspace:** `SourcesConfig` gains the public fields `encoding` and `fallback_encoding`, and `PipelineConfig` gains the public field `decoding`. Code that builds either with a struct literal must set them.
* **scope:** `oxabl_semantic::AnalysisContext` has a new public field, `elided_includes`, so a struct literal of it no longer compiles. Build it with `AnalysisContext::new` and `with_elided_includes`.
* **pipeline:** `ConditionalIncludeClosure` has a new `references` field and is now `#[non_exhaustive]`.
* **workspace:** `SourcesConfig` has a new pub field, `root_relative_include_paths`; `PipelineConfig` has a new pub field, `root_relative_include_paths`; `IncludeContext` has a new pub field, `root_relative_paths`.
* **parser:** StatementKind has a new Put variant; PUT no longer parses to Skipped.
* **pipeline:** CollectedDiagnostics has a new public field, include_origin, so code that builds it with a struct expression must set it.
* **workspace:** SourcesConfig and PipelineConfig gain a pub root_extensions field.
* **index:** index_file takes an IncludeContext instead of a PreprocessorConfig. SharedProducers::build and definitions_in take an IncludeContext instead of a filesystem and a PreprocessorConfig. IndexHandle::set_preprocessor is replaced by set_environment, which takes the PipelineConfig, and IndexEnvironment gains an include_paths field.
* **pipeline:** the edge_set_with callback receives a LintResult without lint findings or type-check diagnostics; edge_set runs no lint rules.
* **lint:** `oxabl_analyze::CollectedDiagnostics` has a new public field, `include_findings`. Code that builds it with a struct literal must set it or use `..Default::default()`.
* **preprocessor:** `PreprocessedFile` has a new pub field, `skipped_includes`.
* **semantic:** `SymbolKind` has a new `Sequence` variant.
* **parser:** StatementKind has a new VariableDeclarationList variant, so exhaustive matches on StatementKind must handle it.
* **lint:** StatementKind::Procedure gains an is_prototype field.

### Features

* **analysis:** add callee summaries and database explanations ([ac6fd5d](https://github.com/oxabl-project/oxabl/commit/ac6fd5d57965e713c8df46086e5c9d5419427682))
* **cli:** add check --watch ([e01b176](https://github.com/oxabl-project/oxabl/commit/e01b176619848dd87a7a5bc1faa5b9f70334513f)), closes [#144](https://github.com/oxabl-project/oxabl/issues/144)
* **cli:** analyse files in parallel with `check --jobs` ([a3a2978](https://github.com/oxabl-project/oxabl/commit/a3a2978132d6c291c1948e428dfa2ff187a5153b))
* **effects:** check index choices against COMPILE ... XREF output ([ed7321b](https://github.com/oxabl-project/oxabl/commit/ed7321bf6a26f5391c215c9de832927bc942d95d))
* **effects:** measure call-graph coverage, summaries and TX004 over a tree ([b3a369c](https://github.com/oxabl-project/oxabl/commit/b3a369ccb65c23defc81ba95ef03f23957d550bf))
* **effects:** strict ABL M4: call graph, database effects, callee summaries, DB001 and explain ([f68126d](https://github.com/oxabl-project/oxabl/commit/f68126d6b8d4f7718558a542abfdc90a43b7cf7e))
* **examples:** count conditional references, include closures and degraded roots in the edge census ([04ef3cd](https://github.com/oxabl-project/oxabl/commit/04ef3cd6e86c814e1366fb70f53d773905ab005c))
* **handles:** add oxabl_handles, lifetimes of dynamic objects per unit ([005ae67](https://github.com/oxabl-project/oxabl/commit/005ae67771f889bd80c71d268554ae43b16b3b3d))
* **handles:** read compound guards, failed NO-ERROR creates and class widget pools ([881727e](https://github.com/oxabl-project/oxabl/commit/881727ee87815748f33a87281d9d1ed56c9f4fac))
* **index:** index classes built from includes through the preprocessor ([1d80f13](https://github.com/oxabl-project/oxabl/commit/1d80f13fed347e40f75eb88940f54db79bcbec1d)), closes [#225](https://github.com/oxabl-project/oxabl/issues/225)
* **lint:** add NL001 and NL002 unknown-value warnings ([17e0c6c](https://github.com/oxabl-project/oxabl/commit/17e0c6c0c6f94ba01729a4b3bf50b3380722cd28))
* **lint:** add NL004 nullable-db-field ([0ea9cd2](https://github.com/oxabl-project/oxabl/commit/0ea9cd24ad501d88c919c0ec4694a793b5443127))
* **lint:** add the strict.access rule DB001 find-in-loop ([df71f57](https://github.com/oxabl-project/oxabl/commit/df71f57b41299e34f0fd02a86733120a378de266))
* **lint:** add the strict.handles rules HD001-HD005 ([0dd3530](https://github.com/oxabl-project/oxabl/commit/0dd3530cbf90c1f073a5243dc501eb6f1a60b6b1))
* **lint:** add the strict.locks rules LK001-LK003 ([318f55f](https://github.com/oxabl-project/oxabl/commit/318f55fd9a7367bf78a6475fb75056bc494abc2f))
* **lint:** add the strict.transactions rules TX001-TX005 ([1253cc8](https://github.com/oxabl-project/oxabl/commit/1253cc83c520d4f321abafe9c7704b76641905bd))
* **lint:** strict ABL M6 slice 1: CL003 signature-mismatch and CL004 unresolved-call ([16f4256](https://github.com/oxabl-project/oxabl/commit/16f425673616cb68c743c902b1d4abf256239e3f))
* **nulls:** count NL003 findings per directory over a tree ([1254ce4](https://github.com/oxabl-project/oxabl/commit/1254ce4793e5b47861d467c2a1d46c6954fc2e1f))
* **nulls:** NL004 nullable-db-field ([7515ae3](https://github.com/oxabl-project/oxabl/commit/7515ae326c0326fd984cc5b61e8a33e49d38e772))
* **nulls:** strict ABL M5: oxabl_nulls, NL001, NL002 and NL003 ([906d636](https://github.com/oxabl-project/oxabl/commit/906d636b6a35509bce15cb92cda5aefda72dd527))
* **nulls:** treat database fields the schema starts at ? as sources of unknown values ([3b39aba](https://github.com/oxabl-project/oxabl/commit/3b39abaecb3b1477f1a2e26444511e27ca7c6ced))
* **parser:** accept USING-imported keyword class names and OE12 VAR lists ([498faa2](https://github.com/oxabl-project/oxabl/commit/498faa2a248db29222384e7735c1aa6ccbe70f57))
* **parser:** head-parse ENABLE, DISABLE, HIDE and VIEW ([d983d80](https://github.com/oxabl-project/oxabl/commit/d983d80ca20ccc87d952289215f20e47bd059980)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse FORM and declare static widgets ([27d2c24](https://github.com/oxabl-project/oxabl/commit/27d2c2487060f605c4f7b042fb12e5a27f62b7a8)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **parser:** head-parse PUT and trim the harvest of OS-* file statements ([ba9faee](https://github.com/oxabl-project/oxabl/commit/ba9faeef75aa39f3b549c9c13b7ae2b2580f2801)), closes [#136](https://github.com/oxabl-project/oxabl/issues/136)
* **pipeline:** list the class and program names a conditional include's target writes ([81462eb](https://github.com/oxabl-project/oxabl/commit/81462eb81a826051c2e285bf6f0d855f5dbd316c))
* **pipeline:** retain include-origin findings with their compilation context ([950e08b](https://github.com/oxabl-project/oxabl/commit/950e08bc61f631828eb57261cc26f00a9b2f166f))
* **preprocessor:** carry include references in not-taken &IF branches ([b1057ac](https://github.com/oxabl-project/oxabl/commit/b1057ac88120afad1ce4d59acb2deb808a3fcc9e))
* **scope:** add oxabl_scope, the compiler's buffer scopes, transaction blocks and locks per unit ([cebe727](https://github.com/oxabl-project/oxabl/commit/cebe727b779e8d0806aa41e60d2968f56ed0cca6))
* **scope:** check the scope engine against COMPILE ... LISTING output ([19f0ae2](https://github.com/oxabl-project/oxabl/commit/19f0ae2d57391ee48d79c747f1a7b81aa9cafe33))
* **scope:** strict-analysis M3: oxabl_scope, the LISTING harness, LK001-LK003 and TX001-TX005 ([d4779c9](https://github.com/oxabl-project/oxabl/commit/d4779c9f0ff420c55403a67b93c773dd24a4c6dd))
* **semantic:** resolve sequence operands against the loaded schema ([95bbbc2](https://github.com/oxabl-project/oxabl/commit/95bbbc25011cdb0bf5341825c8ff072fd67839fb)), closes [#185](https://github.com/oxabl-project/oxabl/issues/185)
* **workspace:** make the root extension set configurable ([8994bb4](https://github.com/oxabl-project/oxabl/commit/8994bb4b21dc869b3c05be77310dd8324049b7e8)), closes [#143](https://github.com/oxabl-project/oxabl/issues/143)
* **workspace:** read source files in a configured encoding ([68164e3](https://github.com/oxabl-project/oxabl/commit/68164e3e46912235b76836838879080fc17f0869))
* **workspace:** search each root's own directory first with root_relative_include_paths ([1793dc7](https://github.com/oxabl-project/oxabl/commit/1793dc7d65eaba696cf115172a04422b2f5b061a))


### Bug Fixes

* **cli:** share callee summaries across check --watch handles ([4552d86](https://github.com/oxabl-project/oxabl/commit/4552d863a6b61fba5c70f44954987735293a954a))
* **handles:** model calls, :HANDLE identity, unmapped frees, COPY-LOB, shadowed frees and a work budget ([05f23ef](https://github.com/oxabl-project/oxabl/commit/05f23ef729196a3175317ac9d3b89815c3042c03))
* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **lexer:** stop printing to stdout on an overflowing number literal ([14d970e](https://github.com/oxabl-project/oxabl/commit/14d970efeacf9ac7b8112772348fbb00ff32f1ed))
* **lint:** leave a recovered parse unjudged by the strict.handles rules ([4396af1](https://github.com/oxabl-project/oxabl/commit/4396af1a570ed4b05bb594d733fdd44d86705c37))
* **lint:** report handle findings anchored in an include at the use site ([b414a76](https://github.com/oxabl-project/oxabl/commit/b414a76e4179e87c6b78a06d8fa732b883a631af))
* **lint:** update example for is_prototype ([601246a](https://github.com/oxabl-project/oxabl/commit/601246ab207e5aa2ace7bb83d551087c8886415b))
* **parser:** read database-qualified names in record statements ([6d8cbf1](https://github.com/oxabl-project/oxabl/commit/6d8cbf10c5e64de5963dde999b0727d24b41e697))
* **scope:** let an include that did not arrive between statements hide a write or a release ([5afe7fd](https://github.com/oxabl-project/oxabl/commit/5afe7fd02ac03eb367e9b5cf08318325605f2575))
* **scope:** pair LISTING blocks by the end of the file path ([8965d2d](https://github.com/oxabl-project/oxabl/commit/8965d2d115bf1e3673a1e33c777184d3492ed78a))
* **semantic:** an unqualified name under an unread superclass is unknowable ([07b4825](https://github.com/oxabl-project/oxabl/commit/07b4825df5c4b3e037d2912aade44fc8df5ed582)), closes [#178](https://github.com/oxabl-project/oxabl/issues/178)
* sweep of 25 open parser, semantic, lint and schema issues ([f01fcce](https://github.com/oxabl-project/oxabl/commit/f01fcce408f13c4c20050f712a683435b57a4a46))
* UPDATE/SET frame fields, shared summaries in check --watch, rustdoc links ([bd0df69](https://github.com/oxabl-project/oxabl/commit/bd0df6971eb692a65dcbc18ac89c160319952a01))


### Performance Improvements

* **check:** scan the SHARED producer map on every core ([fa951a2](https://github.com/oxabl-project/oxabl/commit/fa951a247a9754d992970c543437ba5d0d159b7d))
* **cli:** build the watch cycle's reverse graph on the check's jobs ([7a20d8e](https://github.com/oxabl-project/oxabl/commit/7a20d8e52629b9026b9573dc04fbb03712d8f6b8))
* **examples:** scan the edge_pass producer map on the run's threads ([4a5bde8](https://github.com/oxabl-project/oxabl/commit/4a5bde8455c6e385080fa93d02bd9d645744ebfb))
* **nulls:** bound the work of the null analyses ([edbd5cb](https://github.com/oxabl-project/oxabl/commit/edbd5cb128509b93fd3f51dee3a939430055b3b2))
* **nulls:** bound the work of the null analyses and report units that fall back ([5cebc88](https://github.com/oxabl-project/oxabl/commit/5cebc88ee58a024e00972a8990f1df7483dd53cc))
* **pipeline:** build edge sets without lint rules or type checks ([bcf44d3](https://github.com/oxabl-project/oxabl/commit/bcf44d36ba12efa7fed1558bac1bb1bf4ddc3733)), closes [#218](https://github.com/oxabl-project/oxabl/issues/218)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 1.0.2 to 2.0.0
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_workspace bumped from 2.0.0 to 3.0.0
    * oxabl_preprocessor bumped from 0.6.0 to 0.7.0
    * oxabl_semantic bumped from 2.0.0 to 3.0.0
    * oxabl_schema bumped from 0.3.1 to 0.4.0
    * oxabl_analyze bumped from 2.0.0 to 3.0.0
    * oxabl_pipeline bumped from 2.0.0 to 3.0.0
    * oxabl_lint bumped from 2.0.0 to 3.0.0
    * oxabl_lsp bumped from 2.0.0 to 3.0.0
    * oxabl_daemon bumped from 0.4.0 to 0.5.0
    * oxabl_formatter bumped from 1.0.3 to 2.0.0
  * dev-dependencies
    * oxabl_analyze bumped from 2.0.0 to 3.0.0
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_schema bumped from 0.3.1 to 0.4.0
    * oxabl_workspace bumped from 2.0.0 to 3.0.0
    * oxabl_pipeline bumped from 2.0.0 to 3.0.0
    * oxabl_flow bumped from 0.2.0 to 0.3.0
    * oxabl_handles bumped from 0.1.0 to 0.2.0
    * oxabl_scope bumped from 0.1.0 to 0.2.0
    * oxabl_effects bumped from 0.1.0 to 0.2.0
    * oxabl_nulls bumped from 0.1.0 to 0.2.0
    * oxabl_index bumped from 2.0.0 to 3.0.0

## [2.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v1.1.4...oxabl-v2.0.0) (2026-10-14)


### ⚠ BREAKING CHANGES

* **semantic:** oxabl_semantic::ClassDescriptor (re-exported by oxabl) has a new public field, imports, so struct literals need it. A new public type, ImportContext, is exported from both crates.
* **preprocessor:** PipelineConfig gains the public preprocessor field.

### Features

* **cli:** add check --baseline and --update-baseline ([73f052a](https://github.com/oxabl-project/oxabl/commit/73f052a841c3a6548207dab4dcafbdcdb5d17a2e))
* **cli:** check context-free strict rules in the include files of a walked tree ([7b931f0](https://github.com/oxabl-project/oxabl/commit/7b931f0770f0149ff22c6f0c35658085682797c5))
* **lint:** register CL001, CL002, CL005 and TX006 in their strict groups ([714834e](https://github.com/oxabl-project/oxabl/commit/714834e13ebb313b70c94ca7dc1438215304e3c4))
* **oxabl:** re-export the lint rule registry and lint config types ([4596422](https://github.com/oxabl-project/oxabl/commit/45964228e01e18c33747cf19f5438700c6263101))
* **pipeline:** apply lint overrides per file and warn on unknown names ([e65a26e](https://github.com/oxabl-project/oxabl/commit/e65a26e0e9e68a64895dfe032639c77cbb40f281))
* **preprocessor:** answer the AVM's predefined names ([d996c49](https://github.com/oxabl-project/oxabl/commit/d996c49d821b7e086a4e0dfb691962e3f4c6bd8f)), closes [#216](https://github.com/oxabl-project/oxabl/issues/216)


### Bug Fixes

* **cli:** check a directory that holds only include files ([2090fd4](https://github.com/oxabl-project/oxabl/commit/2090fd449f29617a866339da6b75eb8a97792039))
* **cli:** key baseline paths through the file system ([8a67412](https://github.com/oxabl-project/oxabl/commit/8a67412855655128183d5194df2607ebcac6300f))
* **cli:** make baseline keys survive keyword case and path spelling ([c7ce879](https://github.com/oxabl-project/oxabl/commit/c7ce879b8d27b6dff26a76d683ff2568a3469975))
* **lint:** lower only the findings an includer can change ([4e29dbc](https://github.com/oxabl-project/oxabl/commit/4e29dbc0cf283ae44d61891eb1b44173b0ca53de))
* **lint:** lower the confidence of includer-dependent fragment findings ([4fcec91](https://github.com/oxabl-project/oxabl/commit/4fcec91f4528a01993297ec2456a7555bd969046))
* **preprocessor:** evaluate the functions an &IF names, or say it guessed ([026e29e](https://github.com/oxabl-project/oxabl/commit/026e29e4fc9fff19a17ace4b872f2210d15129da))
* **preprocessor:** expand include references with whitespace inside the braces ([82f05de](https://github.com/oxabl-project/oxabl/commit/82f05dee1506581e02016358d2a747b7a6563f90)), closes [#209](https://github.com/oxabl-project/oxabl/issues/209)
* **semantic:** read a parent's supertypes through the declaring file's imports ([fcfc554](https://github.com/oxabl-project/oxabl/commit/fcfc55497b368819c74d5d2d8454010f083d9892))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 1.0.4 to 2.0.0
    * oxabl_lexer bumped from 1.0.1 to 1.0.2
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_ast bumped from 1.0.0 to 2.0.0
    * oxabl_workspace bumped from 1.0.3 to 2.0.0
    * oxabl_preprocessor bumped from 0.5.2 to 0.6.0
    * oxabl_semantic bumped from 1.1.1 to 2.0.0
    * oxabl_schema bumped from 0.3.0 to 0.3.1
    * oxabl_analyze bumped from 1.1.4 to 2.0.0
    * oxabl_pipeline bumped from 1.2.1 to 2.0.0
    * oxabl_lint bumped from 1.1.1 to 2.0.0
    * oxabl_lsp bumped from 1.0.3 to 2.0.0
    * oxabl_daemon bumped from 0.3.2 to 0.4.0
    * oxabl_formatter bumped from 1.0.2 to 1.0.3
  * dev-dependencies
    * oxabl_analyze bumped from 1.1.4 to 2.0.0
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_schema bumped from 0.3.0 to 0.3.1
    * oxabl_workspace bumped from 1.0.3 to 2.0.0
    * oxabl_pipeline bumped from 1.2.1 to 2.0.0
    * oxabl_flow bumped from 0.1.0 to 0.2.0

## [1.1.4](https://github.com/oxabl-project/oxabl/compare/oxabl-v1.1.3...oxabl-v1.1.4) (2026-10-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 1.0.3 to 1.0.4
    * oxabl_semantic bumped from 1.1.0 to 1.1.1
    * oxabl_analyze bumped from 1.1.3 to 1.1.4
    * oxabl_pipeline bumped from 1.2.0 to 1.2.1
    * oxabl_lint bumped from 1.1.0 to 1.1.1
    * oxabl_lsp bumped from 1.0.2 to 1.0.3
    * oxabl_daemon bumped from 0.3.1 to 0.3.2
    * oxabl_formatter bumped from 1.0.1 to 1.0.2
  * dev-dependencies
    * oxabl_analyze bumped from 1.1.3 to 1.1.4
    * oxabl_pipeline bumped from 1.2.0 to 1.2.1

## [1.1.3](https://github.com/oxabl-project/oxabl/compare/oxabl-v1.1.2...oxabl-v1.1.3) (2026-09-21)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_semantic bumped from 1.0.3 to 1.1.0
    * oxabl_schema bumped from 0.2.3 to 0.3.0
    * oxabl_analyze bumped from 1.1.2 to 1.1.3
    * oxabl_pipeline bumped from 1.1.2 to 1.2.0
    * oxabl_lint bumped from 1.0.3 to 1.1.0
    * oxabl_lsp bumped from 1.0.1 to 1.0.2
    * oxabl_daemon bumped from 0.3.0 to 0.3.1
  * dev-dependencies
    * oxabl_analyze bumped from 1.1.2 to 1.1.3
    * oxabl_schema bumped from 0.2.3 to 0.3.0
    * oxabl_pipeline bumped from 1.1.2 to 1.2.0

## [1.1.2](https://github.com/oxabl-project/oxabl/compare/oxabl-v1.1.1...oxabl-v1.1.2) (2026-09-21)


### Bug Fixes

* analyze include roots as fragments ([#166](https://github.com/oxabl-project/oxabl/issues/166)) ([dba8a3c](https://github.com/oxabl-project/oxabl/commit/dba8a3cb0cdea9f753ae6e1161bd36aeb3014409))
* **daemon:** close the registry's symlink hole and stop the probe taking the lock it tests ([#173](https://github.com/oxabl-project/oxabl/issues/173)) ([3fa0bc2](https://github.com/oxabl-project/oxabl/commit/3fa0bc2c402cab88218372fed7d9c3400148bc05))
* **daemon:** move the socket and lock to the runtime directory, and key discovery on a canonical root ([#186](https://github.com/oxabl-project/oxabl/issues/186)) ([68c6a6f](https://github.com/oxabl-project/oxabl/commit/68c6a6f571013e47d694e7685de1ace222e3b7ce))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 1.0.2 to 1.0.3
    * oxabl_workspace bumped from 1.0.2 to 1.0.3
    * oxabl_preprocessor bumped from 0.5.1 to 0.5.2
    * oxabl_semantic bumped from 1.0.2 to 1.0.3
    * oxabl_schema bumped from 0.2.2 to 0.2.3
    * oxabl_analyze bumped from 1.1.1 to 1.1.2
    * oxabl_pipeline bumped from 1.1.1 to 1.1.2
    * oxabl_lint bumped from 1.0.2 to 1.0.3
    * oxabl_lsp bumped from 1.0.0 to 1.0.1
    * oxabl_daemon bumped from 0.2.0 to 0.3.0
    * oxabl_formatter bumped from 1.0.0 to 1.0.1
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.2.0 to 0.3.0
    * oxabl_analyze bumped from 1.1.1 to 1.1.2
    * oxabl_schema bumped from 0.2.2 to 0.2.3
    * oxabl_workspace bumped from 1.0.2 to 1.0.3
    * oxabl_pipeline bumped from 1.1.1 to 1.1.2

## [1.1.1](https://github.com/oxabl-project/oxabl/compare/oxabl-v1.1.0...oxabl-v1.1.1) (2026-08-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 1.0.1 to 1.0.2
    * oxabl_workspace bumped from 1.0.1 to 1.0.2
    * oxabl_preprocessor bumped from 0.5.0 to 0.5.1
    * oxabl_semantic bumped from 1.0.1 to 1.0.2
    * oxabl_schema bumped from 0.2.1 to 0.2.2
    * oxabl_analyze bumped from 1.1.0 to 1.1.1
    * oxabl_pipeline bumped from 1.1.0 to 1.1.1
    * oxabl_lint bumped from 1.0.1 to 1.0.2
    * oxabl_lsp bumped from 0.1.2 to 1.0.0
    * oxabl_daemon bumped from 0.1.1 to 0.2.0
    * oxabl_formatter bumped from 0.1.2 to 1.0.0
    * oxabl_style bumped from 0.1.0 to 0.2.0
  * dev-dependencies
    * oxabl_daemon_protocol bumped from 0.1.0 to 0.2.0
    * oxabl_analyze bumped from 1.1.0 to 1.1.1
    * oxabl_schema bumped from 0.2.1 to 0.2.2
    * oxabl_workspace bumped from 1.0.1 to 1.0.2
    * oxabl_pipeline bumped from 1.1.0 to 1.1.1

## [1.1.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v1.0.0...oxabl-v1.1.0) (2026-08-12)


### Features

* answer who depends on this, and what must rebuild ([#164](https://github.com/oxabl-project/oxabl/issues/164)) ([9284e18](https://github.com/oxabl-project/oxabl/commit/9284e1887efb00788532209495108d750b1a97b8))
* the daemon session core, and the wire a client can afford ([#165](https://github.com/oxabl-project/oxabl/issues/165)) ([5184c04](https://github.com/oxabl-project/oxabl/commit/5184c0470ebe55c83241ef8c72a5976d4e6de235))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 1.0.0 to 1.0.1
    * oxabl_lexer bumped from 1.0.0 to 1.0.1
    * oxabl_common bumped from 1.0.0 to 1.1.0
    * oxabl_workspace bumped from 1.0.0 to 1.0.1
    * oxabl_preprocessor bumped from 0.4.0 to 0.5.0
    * oxabl_semantic bumped from 1.0.0 to 1.0.1
    * oxabl_schema bumped from 0.2.0 to 0.2.1
    * oxabl_analyze bumped from 1.0.0 to 1.1.0
    * oxabl_pipeline bumped from 1.0.0 to 1.1.0
    * oxabl_lint bumped from 1.0.0 to 1.0.1
    * oxabl_lsp bumped from 0.1.1 to 0.1.2
    * oxabl_daemon bumped from 0.1.0 to 0.1.1
    * oxabl_formatter bumped from 0.1.1 to 0.1.2
  * dev-dependencies
    * oxabl_analyze bumped from 1.0.0 to 1.1.0
    * oxabl_common bumped from 1.0.0 to 1.1.0
    * oxabl_schema bumped from 0.2.0 to 0.2.1
    * oxabl_workspace bumped from 1.0.0 to 1.0.1
    * oxabl_pipeline bumped from 1.0.0 to 1.1.0

## [1.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v0.5.0...oxabl-v1.0.0) (2026-08-04)


### ⚠ BREAKING CHANGES

* `SymbolTable::inherited_member_type` and `record_inherited_member_type` are removed; read `Symbol::data_type`.
* **semantic:** UnresolvedReason gains NotFoundInWorkspace and Unknowable. An exhaustive match on it will no longer compile. Both are skip-listed by every lint rule, so no diagnostic changes.
* **pipeline:** `oxabl check` no longer reports parse conformance. It lints and reports formatting drift, and its --json shape has changed accordingly. The previous behaviour, report text, --json shape, and exit codes are available unchanged as `oxabl conformance`.
* **api:** `oxabl::parse`, `oxabl::analyze`, `oxabl::analyze_with_fs`, and `oxabl_formatter::format_source` are deprecated in favor of their `try_*` siblings. They still compile and behave identically; callers denying deprecation warnings will need to migrate or allow them.
* **api:** the `oxabl` umbrella no longer glob-re-exports its sub-crates at the crate root; consumers use the named modules (e.g. `oxabl::ast::Statement`). `oxabl_parser` no longer exposes its `skip_to_*` recovery helpers or its `expressions`/`statements` modules.

### Features

* add find_statements example to extract AST statements as CSV ([#76](https://github.com/oxabl-project/oxabl/issues/76)) ([ddeffa2](https://github.com/oxabl-project/oxabl/commit/ddeffa21fd7fe6a683b63a59cc46eadb218781c5))
* **api:** analyze() convenience, AnalyzeOptions, and schema conveniences ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#115](https://github.com/oxabl-project/oxabl/issues/115)) ([3b4dd6e](https://github.com/oxabl-project/oxabl/commit/3b4dd6ec3e72a246019f2099c383b6a11350a15f))
* **api:** curated public facade + parse() convenience ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#113](https://github.com/oxabl-project/oxabl/issues/113)) ([dd496e0](https://github.com/oxabl-project/oxabl/commit/dd496e080212462b2d7463dd172a59806764b589))
* **api:** diagnostic renderer, Display, and serde on the diagnostic family ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#114](https://github.com/oxabl-project/oxabl/issues/114)) ([0681257](https://github.com/oxabl-project/oxabl/commit/068125785a379b1ba5d0a5ec59b71138841d5312))
* **api:** format_source() convenience and a streaming lexer iterator ([#55](https://github.com/oxabl-project/oxabl/issues/55)) ([#116](https://github.com/oxabl-project/oxabl/issues/116)) ([f285ca0](https://github.com/oxabl-project/oxabl/commit/f285ca096b6575df560b3216d3f2f4a855101c61))
* **api:** panic-safe parse, analyze, and format entry points, and browser crash recovery ([#135](https://github.com/oxabl-project/oxabl/issues/135)) ([2e87258](https://github.com/oxabl-project/oxabl/commit/2e8725842c6ed1266607b36023a6b58f4c289ad0))
* **ast:** full-fidelity spans on AST wrapper nodes ([#91](https://github.com/oxabl-project/oxabl/issues/91)) ([2e774b1](https://github.com/oxabl-project/oxabl/commit/2e774b1338bd9c9ff0db014e2cdc238db10801a7))
* auto-load oxabl.toml include paths + loud unresolvable-include diagnostic ([6447178](https://github.com/oxabl-project/oxabl/commit/64471788cd3436c8f62fe64b8f9b5d6684c03550))
* auto-load oxabl.toml include paths + loud unresolvable-include diagnostic ([bf346d8](https://github.com/oxabl-project/oxabl/commit/bf346d80b5e9d9b390a7fa3ffa4e38c6dbd7023f))
* **cli:** oxabl format CLI + oxabl.toml [workspace.style] discovery (Track B slice 4) ([#94](https://github.com/oxabl-project/oxabl/issues/94)) ([a290fed](https://github.com/oxabl-project/oxabl/commit/a290fedee88b31e21e668b992c35a494428df39a))
* judge the cross-file population, and drain the top of the unmodelled-statement suppression ([#153](https://github.com/oxabl-project/oxabl/issues/153)) ([a1e03e6](https://github.com/oxabl-project/oxabl/commit/a1e03e6e1484ebd1bf3a7e6b194c74df8affbc4b))
* **lsp:** ship `oxabl lsp` diagnostics-to-editor skeleton ([#90](https://github.com/oxabl-project/oxabl/issues/90)) ([d025e3d](https://github.com/oxabl-project/oxabl/commit/d025e3da8f97337e66d4ead1685ae38f88573adf))
* **oxabl_analyze:** add dump crate + oxabl analyze subcommand (Phase 6) ([47153ea](https://github.com/oxabl-project/oxabl/commit/47153eae53f9b1306dfa5bc50b919c736ca3a2ed))
* **pipeline:** one shared lint and format run behind every client ([#140](https://github.com/oxabl-project/oxabl/issues/140)) ([58d961e](https://github.com/oxabl-project/oxabl/commit/58d961e7d9b77e8887c78ee69580e60cc07f279f))
* **pipeline:** wire cross-file resolution into every client, and prove they agree ([#148](https://github.com/oxabl-project/oxabl/issues/148)) ([967331b](https://github.com/oxabl-project/oxabl/commit/967331bc7b4a0ae288dc5398a9f1c01d4be9278a))
* schema-backed symbol resolution for single-file field validation ([91d6097](https://github.com/oxabl-project/oxabl/commit/91d6097ed888c10d9f4c268d93bc5225bd72c055))
* **semantic:** the cross-file resolution seam, with the rules held still ([#146](https://github.com/oxabl-project/oxabl/issues/146)) ([3cee2c0](https://github.com/oxabl-project/oxabl/commit/3cee2c0a032c3e9d8176ca2740ed9c065e84824e))
* **vscode:** LSP client extension for format-on-save and diagnostics ([#104](https://github.com/oxabl-project/oxabl/issues/104)) ([cff70d7](https://github.com/oxabl-project/oxabl/commit/cff70d736da22dc8811293dad5539e7899a9275e))


### Bug Fixes

* ADM2 mid-line &IF ([#65](https://github.com/oxabl-project/oxabl/issues/65)) and xp-property BUFFER-FIELD path ([#66](https://github.com/oxabl-project/oxabl/issues/66)) ([#67](https://github.com/oxabl-project/oxabl/issues/67)) ([872c741](https://github.com/oxabl-project/oxabl/commit/872c7411bdd0d9d8a91a695993fbc390f159ebe6))
* correct AST span-seeding placement (supersedes merged version) ([#88](https://github.com/oxabl-project/oxabl/issues/88)) ([7172c66](https://github.com/oxabl-project/oxabl/commit/7172c66c89b413b513833a97699fb85404ff05a9))
* expand undefined {&macro} references to empty string ([3397101](https://github.com/oxabl-project/oxabl/commit/3397101f82cbf5cb405dd9c2a954c25896a4d403))
* resolve PR [#140](https://github.com/oxabl-project/oxabl/issues/140) review findings ([#141](https://github.com/oxabl-project/oxabl/issues/141)) ([dd0849e](https://github.com/oxabl-project/oxabl/commit/dd0849ea72d38ee68c404af1d2414b093ef64459))
* **semantic:** accumulate read/write counts on schema field symbols ([#60](https://github.com/oxabl-project/oxabl/issues/60)) ([#112](https://github.com/oxabl-project/oxabl/issues/112)) ([c70c768](https://github.com/oxabl-project/oxabl/commit/c70c7681323801dcfc2189e66590a7aa1f8403f3))
* stop three lint rules reporting variables that unmodelled statements touch ([#137](https://github.com/oxabl-project/oxabl/issues/137)) ([28c0a1e](https://github.com/oxabl-project/oxabl/commit/28c0a1e92950596d815acbb654c871036c4ed6b1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 0.6.0 to 1.0.0
    * oxabl_lexer bumped from 0.4.1 to 1.0.0
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_ast bumped from 0.5.0 to 1.0.0
    * oxabl_workspace bumped from 0.4.0 to 1.0.0
    * oxabl_preprocessor bumped from 0.3.1 to 0.4.0
    * oxabl_semantic bumped from 0.1.0 to 1.0.0
    * oxabl_schema bumped from 0.1.0 to 0.2.0
    * oxabl_analyze bumped from 0.1.0 to 1.0.0
    * oxabl_pipeline bumped from 0.1.0 to 1.0.0
    * oxabl_lint bumped from 0.1.0 to 1.0.0
    * oxabl_lsp bumped from 0.1.0 to 0.1.1
    * oxabl_formatter bumped from 0.1.0 to 0.1.1
  * dev-dependencies
    * oxabl_analyze bumped from 0.1.0 to 1.0.0
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_schema bumped from 0.1.0 to 0.2.0
    * oxabl_workspace bumped from 0.4.0 to 1.0.0
    * oxabl_pipeline bumped from 0.1.0 to 1.0.0

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v0.4.0...oxabl-v0.5.0) (2026-04-16)


### Features

* **cli:** wire preprocessor into `oxabl check --preprocess` ([4ba5def](https://github.com/oxabl-project/oxabl/commit/4ba5defc9a1fad54022a05a9af6d493d898038a1))
* **workspace:** add oxabl_workspace crate with config, file system, and file discovery ([02b4e67](https://github.com/oxabl-project/oxabl/commit/02b4e672ab34afecc7e0277bfdd90dbc18a529ed))


### Bug Fixes

* **check:** silence &MESSAGE noise and only surface error-level preprocessor diagnostics ([5e2b811](https://github.com/oxabl-project/oxabl/commit/5e2b811c009f62eb96718b226a5ed1c0ec2a203c))
* **parser:** handle implicit output, widget attrs, bare field access, and assign gaps ([ed66678](https://github.com/oxabl-project/oxabl/commit/ed66678bab364f9deb77e7c96f725404fa3e789a))
* **preprocessor:** handle whitespace after include name, surface diagnostics ([f1510fe](https://github.com/oxabl-project/oxabl/commit/f1510fe346bb7ba10a575e62f6e3e12b75732f6d))
* **preprocessor:** skip .i files in check command and preserve undefined refs ([84ff0a2](https://github.com/oxabl-project/oxabl/commit/84ff0a2850d9344758be60ba61cb8f9f96161183))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 0.5.0 to 0.6.0
    * oxabl_lexer bumped from 0.4.0 to 0.4.1
    * oxabl_common bumped from 0.4.0 to 0.5.0
    * oxabl_workspace bumped from 0.3.0 to 0.4.0
    * oxabl_preprocessor bumped from 0.3.0 to 0.3.1

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v0.3.2...oxabl-v0.4.0) (2026-04-13)


### Features

* **cli:** Add codebase validation CLI with `oxabl check` ([c31438c](https://github.com/oxabl-project/oxabl/commit/c31438c730c2aaaa87d6da1e41ad3a28a2c66a57))
* **parser:** Support LIKE syntax in DEFINE VARIABLE, DEFINE PARAMETER, and VAR ([edf3b84](https://github.com/oxabl-project/oxabl/commit/edf3b8463dc6b32afb564352546b4312877fdcf8))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 0.4.0 to 0.5.0
    * oxabl_lexer bumped from 0.3.1 to 0.4.0
    * oxabl_common bumped from 0.3.0 to 0.4.0
    * oxabl_ast bumped from 0.4.0 to 0.5.0

## [0.3.2](https://github.com/oxabl-project/oxabl/compare/oxabl-v0.3.1...oxabl-v0.3.2) (2026-04-04)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 0.3.1 to 0.4.0
    * oxabl_ast bumped from 0.3.0 to 0.4.0

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl-v0.3.0...oxabl-v0.3.1) (2026-04-03)


### Bug Fixes

* add versions to deps ([0d1b3d9](https://github.com/oxabl-project/oxabl/commit/0d1b3d951b3ce8b2f617c9b328644fad2ce1a551))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_parser bumped from 0.3.0 to 0.3.1
    * oxabl_lexer bumped from 0.3.0 to 0.3.1

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v0.2.0...oxabl-v0.3.0) (2026-04-03)


### Features

* **workspace:** Add publish job to release workflow and add required fields to crates ([e819219](https://github.com/oxabl-project/oxabl/commit/e81921955ff078af912aa3e590673ffe3ed576fa))
* **workspace:** Add publish job to release workflow and add required… ([439b2f5](https://github.com/oxabl-project/oxabl/commit/439b2f5397bc899948fd38227fe98f7b667c18db))

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v0.1.0...oxabl-v0.2.0) (2026-04-03)


### Features

* **ast,parser:** add initial AST literal types and token conversion ([f4ce601](https://github.com/oxabl-project/oxabl/commit/f4ce601f564e5d89e15f8d983cb459e3ff0e968a))
* **common:** Added common lib with Source Map ([b1ae472](https://github.com/oxabl-project/oxabl/commit/b1ae472e081cc8b01f86d3e14f255e96ad63fe9f))
* **oxabl:** Initial commit, includes oxabl, oxabl_lexer, oxable_parser ([a21760b](https://github.com/oxabl-project/oxabl/commit/a21760b5b749d3ff1f810c42ec941433d02fe675))
