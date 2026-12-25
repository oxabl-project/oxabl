# Changelog

## [0.20.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.19.0...oxabl_vscode-v0.20.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003))
* refactorings, test databases from .df files, builds keyed by the schema a unit uses, and faster checks ([#1002](https://github.com/oxabl-project/oxabl/issues/1002))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* **build:** the compile key and the environment identity are v2, so every unit compiles once and no v1 cache entry is used.
* **rename:** rename classes, programs and members, warn of dynamic code, and start from a stored index ([#988](https://github.com/oxabl-project/oxabl/issues/988))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945))

### Features

* **build:** compile the classes of [build].entry_classes from their own directory ([#947](https://github.com/oxabl-project/oxabl/issues/947)) ([0664e19](https://github.com/oxabl-project/oxabl/commit/0664e1906e4df573d704d3d4f4a3e01e8274c2c3))
* **build:** keep the users of a class whose signature did not change ([#993](https://github.com/oxabl-project/oxabl/issues/993)) ([295e17a](https://github.com/oxabl-project/oxabl/commit/295e17a096ba9ee7715a9078ce96073d0d2a40a6))
* **builtin:** built-in classes from a reflected catalog ([#872](https://github.com/oxabl-project/oxabl/issues/872)) ([3e4f393](https://github.com/oxabl-project/oxabl/commit/3e4f393a86942b21abb32f7214dac9b99161c9e8))
* **check:** baseline ratchet, whole-span baseline hashes, SARIF and GitHub output ([#959](https://github.com/oxabl-project/oxabl/issues/959)) ([abaee3d](https://github.com/oxabl-project/oxabl/commit/abaee3d77300e2f35e3e7da149a96c0b29d41d2e))
* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* **debug:** launch a class method, and confirm include breakpoints only where the AVM stops ([#967](https://github.com/oxabl-project/oxabl/issues/967)) ([f18c050](https://github.com/oxabl-project/oxabl/commit/f18c0508985ff0314974797ba77bf1d1e7a66a96))
* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003)) ([403c6b6](https://github.com/oxabl-project/oxabl/commit/403c6b6ead0231c4a55a595fe6fc78bfa6d683bc))
* **lint:** classify sensitive database fields, and report where they leave the program ([#974](https://github.com/oxabl-project/oxabl/issues/974)) ([411eafc](https://github.com/oxabl-project/oxabl/commit/411eafc5d003dea6cf01a6b4968453fd18f2c97d))
* **lint:** flow rules, hints on findings, and exact counts on routine lenses ([#972](https://github.com/oxabl-project/oxabl/issues/972)) ([23b218c](https://github.com/oxabl-project/oxabl/commit/23b218c792e0022516747bbd0b97b9a8236e3313))
* **lint:** report unsafe database writes and broken class contracts ([#971](https://github.com/oxabl-project/oxabl/issues/971)) ([09121a3](https://github.com/oxabl-project/oxabl/commit/09121a352e32ee53519985529f59b921a7b06c8b))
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

* **daemon:** keep one daemon after an update, and keep its exit reason ([#962](https://github.com/oxabl-project/oxabl/issues/962)) ([0016b01](https://github.com/oxabl-project/oxabl/commit/0016b01643325de45c3762368100c9055204cf9d))
* judge class names in headers and operands, and members of WinForms controls ([#963](https://github.com/oxabl-project/oxabl/issues/963)) ([216dd87](https://github.com/oxabl-project/oxabl/commit/216dd878b10a7c2ab4072166e56858543f046a9d))
* **vscode:** validate oxabl.toml in the editor, and wait for events in a build scenario ([#969](https://github.com/oxabl-project/oxabl/issues/969)) ([10806b7](https://github.com/oxabl-project/oxabl/commit/10806b78fc7ec4fa04342120c09ad8d95ba6bd26))


### Performance Improvements

* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))

## [0.19.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.18.0...oxabl_vscode-v0.19.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.
* **schema:** oxabl check lints the configured .df files under its path and a .df file named on the command line, so a project with such a file can get new findings and a new exit code. The daemon contract goes from 8 to 9.

### Features

* **build:** keep compiler warnings across builds and print a build log ([#924](https://github.com/oxabl-project/oxabl/issues/924)) ([4ecefa1](https://github.com/oxabl-project/oxabl/commit/4ecefa1e2852c077b0d68db689fe3b77dfe9397c))
* **schema:** .df files as a language, the .df rules and the schema tree from the daemon ([#908](https://github.com/oxabl-project/oxabl/issues/908)) ([40c7494](https://github.com/oxabl-project/oxabl/commit/40c7494f1e9c5b5cbe8070d343e96aac555ac2fd))
* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))
* **workspace:** read sources in the single-byte code pages of OpenEdge ([#922](https://github.com/oxabl-project/oxabl/issues/922)) ([5e48a53](https://github.com/oxabl-project/oxabl/commit/5e48a53fc544f4b986b50091beabb72c1774780c))


### Bug Fixes

* **deps:** patch security advisories (salsa, rusqlite, serde_json, rustls, vite, vitest and others) ([#935](https://github.com/oxabl-project/oxabl/issues/935)) ([ff5690c](https://github.com/oxabl-project/oxabl/commit/ff5690cf33425c9782f6184e9e09e7f0127161c9))
* **parser:** accept seven legal ABL forms that the parser rejected ([#925](https://github.com/oxabl-project/oxabl/issues/925)) ([0ecb64a](https://github.com/oxabl-project/oxabl/commit/0ecb64a67fec131c8afea9cdea0ca62eaa518b4c))

## [0.18.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.17.2...oxabl_vscode-v0.18.0) (2026-12-07)


### Features

* **vscode:** add oxabl: Initialize Project command and bundle oxabl 10.1.0 ([#897](https://github.com/oxabl-project/oxabl/issues/897)) ([95568b2](https://github.com/oxabl-project/oxabl/commit/95568b208cc8e501a21b79780a5f0c7643bc58fc))

## [0.17.2](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.17.1...oxabl_vscode-v0.17.2) (2026-12-06)


### Bug Fixes

* **vscode:** bundle oxabl 10.0.2 and its fixes in the platform VSIXs ([#889](https://github.com/oxabl-project/oxabl/issues/889)) ([120742d](https://github.com/oxabl-project/oxabl/commit/120742d76aeb474dd85e96e6ae75e1a5d1436982))

## [0.17.1](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.17.0...oxabl_vscode-v0.17.1) (2026-12-04)


### Bug Fixes

* **vscode:** give the Marketplace and Open VSX listing a short README ([#867](https://github.com/oxabl-project/oxabl/issues/867)) ([b51c9c6](https://github.com/oxabl-project/oxabl/commit/b51c9c6595e0346330580b498813e2a8abcb45e8))

## [0.17.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.16.0...oxabl_vscode-v0.17.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **vscode:** extension icon and marketplace banner ([#866](https://github.com/oxabl-project/oxabl/issues/866)) ([86b2d88](https://github.com/oxabl-project/oxabl/commit/86b2d88dac6ff9f67a13ec5b05f757364e9f1709))
* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))

## [0.16.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.15.0...oxabl_vscode-v0.16.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708))

### Features

* **build:** compile views (listing, debug list, XREF, preprocess) and check syntax ([#691](https://github.com/oxabl-project/oxabl/issues/691)) ([da52980](https://github.com/oxabl-project/oxabl/commit/da5298038b0788db7254a09787351b624426d065))
* **build:** key encrypted units by the files they could read ([#719](https://github.com/oxabl-project/oxabl/issues/719)) ([4a02a38](https://github.com/oxabl-project/oxabl/commit/4a02a38e42a0dfc023b01ea328ab06959f617b39))
* **build:** run an optional startup program in each build worker ([#730](https://github.com/oxabl-project/oxabl/issues/730)) ([8954534](https://github.com/oxabl-project/oxabl/commit/895453431630d89c450bd842e167dcf4e3cc7b43))
* **dap:** debug include files and map paths between the editor and the AVM ([#744](https://github.com/oxabl-project/oxabl/issues/744)) ([e2a94f6](https://github.com/oxabl-project/oxabl/commit/e2a94f62c2bd19bf22b3113188d81165c6d290a1))
* **dap:** debug PASOE code, conditions and logpoints, set a variable, and read members by their plain name ([#817](https://github.com/oxabl-project/oxabl/issues/817)) ([78b654a](https://github.com/oxabl-project/oxabl/commit/78b654a0c72dcba7c8b355ad4c516e78937fa08f))
* **dap:** show the variables of a stopped program and evaluate references ([#738](https://github.com/oxabl-project/oxabl/issues/738)) ([05d1b8f](https://github.com/oxabl-project/oxabl/commit/05d1b8faeb5cd8323969d7c85abe803270c19339))
* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))
* **lsp:** complete types after AS, NEW and INHERITS with the USING edit ([#678](https://github.com/oxabl-project/oxabl/issues/678)) ([109172e](https://github.com/oxabl-project/oxabl/commit/109172e10b6a683babc6b8bc6a1a8ff2b38465c5))
* **lsp:** fill the arguments of a call chosen from completion ([#621](https://github.com/oxabl-project/oxabl/issues/621)) ([e05a849](https://github.com/oxabl-project/oxabl/commit/e05a84915752a68d79b2a92a46e4dc0edf5fc7fc))
* **lsp:** fill the arguments of method and constructor calls ([#687](https://github.com/oxabl-project/oxabl/issues/687)) ([b456d74](https://github.com/oxabl-project/oxabl/commit/b456d74127980d89402f4a17b0f7ccbc1ab1fec6))
* **lsp:** source actions to fix keyword case and expand abbreviations ([#690](https://github.com/oxabl-project/oxabl/issues/690)) ([55e75ca](https://github.com/oxabl-project/oxabl/commit/55e75cadc42fdb34008fc268f4f481a462a5b31d))
* **lsp:** source actions to organize USINGs and strip AppBuilder markup ([#709](https://github.com/oxabl-project/oxabl/issues/709)) ([f8701a4](https://github.com/oxabl-project/oxabl/commit/f8701a4636fc649274ea7e375256be57a2cf77f5))
* **release:** a Windows x86_64 binary and a PowerShell installer ([#689](https://github.com/oxabl-project/oxabl/issues/689)) ([b52fbc6](https://github.com/oxabl-project/oxabl/commit/b52fbc69778f66cf7ac841c1e39563f47f7bb3b8))
* **tools:** let agents build and read compile views ([#720](https://github.com/oxabl-project/oxabl/issues/720)) ([7264dab](https://github.com/oxabl-project/oxabl/commit/7264daba07b20037a50b65ca3d58d87a43f57e13))
* **vscode:** add a documentation view with the page at the cursor ([#734](https://github.com/oxabl-project/oxabl/issues/734)) ([e2b6ce2](https://github.com/oxabl-project/oxabl/commit/e2b6ce24ed0100e44dc29ae6f5ae5d077dd82ea2))
* **vscode:** debug ABL programs with oxabl debug-adapter ([#739](https://github.com/oxabl-project/oxabl/issues/739)) ([72faa4f](https://github.com/oxabl-project/oxabl/commit/72faa4f35f1c2295700e917e55a8cabd213b9344))
* **vscode:** highlight the read-only side of a diff ([#725](https://github.com/oxabl-project/oxabl/issues/725)) ([e3d91bf](https://github.com/oxabl-project/oxabl/commit/e3d91bf70555e7875062127c65c0bb4f53b17ff4))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708)) ([09c0908](https://github.com/oxabl-project/oxabl/commit/09c090804493e4792acd2066de13173c1aa376db))
* **vscode:** run a program and open the OpenEdge tools ([#726](https://github.com/oxabl-project/oxabl/issues/726)) ([d3bb0f2](https://github.com/oxabl-project/oxabl/commit/d3bb0f23fbc684ba469b2ff17a4198266d83bbdc))
* **vscode:** show a line of a saved doc page in the hover of a built-in ([#735](https://github.com/oxabl-project/oxabl/issues/735)) ([afc037a](https://github.com/oxabl-project/oxabl/commit/afc037a44215aa975c3d730249ed7ea0255727fe))
* **vscode:** start one language server for each workspace folder ([#646](https://github.com/oxabl-project/oxabl/issues/646)) ([264452c](https://github.com/oxabl-project/oxabl/commit/264452c61ca124bdd8724a5f3787087df3d9be60)), closes [#633](https://github.com/oxabl-project/oxabl/issues/633)


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))

## [0.15.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.14.0...oxabl_vscode-v0.15.0) (2026-11-27)


### Features

* **lsp:** complete the members of a class after obj: ([#620](https://github.com/oxabl-project/oxabl/issues/620)) ([c5f0f8d](https://github.com/oxabl-project/oxabl/commit/c5f0f8d6b232b74b1b83e1242b1cac310f39b779))
* **lsp:** show a parameter include as one entry in signature help, hints and hover ([#619](https://github.com/oxabl-project/oxabl/issues/619)) ([d278cc6](https://github.com/oxabl-project/oxabl/commit/d278cc6e2aaa0d40943ef7ac562e5e015cee0d70))


### Performance Improvements

* **daemon:** keep the subtype index and build it in the background after the first request ([#622](https://github.com/oxabl-project/oxabl/issues/622)) ([57c62aa](https://github.com/oxabl-project/oxabl/commit/57c62aa199dc7781021a9d279fb60bd9102c182d))

## [0.14.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.13.0...oxabl_vscode-v0.14.0) (2026-11-27)


### Features

* **lsp:** code completion for keywords, snippets and names in scope ([#534](https://github.com/oxabl-project/oxabl/issues/534)) ([e600394](https://github.com/oxabl-project/oxabl/commit/e6003942dd5ee81663503acc3ed0422689f80348))
* **lsp:** complete records, fields, RUN targets, include files and preprocessor names ([#546](https://github.com/oxabl-project/oxabl/issues/546)) ([6d30754](https://github.com/oxabl-project/oxabl/commit/6d30754e74636091f7c90fc981dd98b5e5b2823c))
* **lsp:** declarations from include files in the outline ([#543](https://github.com/oxabl-project/oxabl/issues/543)) ([6cb14cf](https://github.com/oxabl-project/oxabl/commit/6cb14cfa78751724c799ff61bed2a01579e0e285))
* **lsp:** format a selection ([#540](https://github.com/oxabl-project/oxabl/issues/540)) ([b1cedcb](https://github.com/oxabl-project/oxabl/commit/b1cedcbdcae6a809d11f9918358599e39ea60361))
* **lsp:** go to implementation, super method and type hierarchy ([#531](https://github.com/oxabl-project/oxabl/issues/531)) ([578188c](https://github.com/oxabl-project/oxabl/commit/578188ca8f9ce6c59561500e67bddf0964838b13))
* **lsp:** reference-count code lenses ([#532](https://github.com/oxabl-project/oxabl/issues/532)) ([1af858b](https://github.com/oxabl-project/oxabl/commit/1af858b6fdaa262d205abe24d5e34a24b1491ed9))
* **lsp:** signature help and parameter-name inlay hints ([#533](https://github.com/oxabl-project/oxabl/issues/533)) ([eaeab6b](https://github.com/oxabl-project/oxabl/commit/eaeab6be41c16d152b1b3042b34d4244580d8046))


### Bug Fixes

* **lsp:** wait for a slow daemon start ([#545](https://github.com/oxabl-project/oxabl/issues/545)) ([8445706](https://github.com/oxabl-project/oxabl/commit/8445706fc1fa4ecd00a4d70335fef03cfffd8bc7))


### Performance Improvements

* **lsp:** resolve the reference lenses of a file in one search ([#592](https://github.com/oxabl-project/oxabl/issues/592)) ([91d9306](https://github.com/oxabl-project/oxabl/commit/91d930645dbc1d54ae5e9ec4a3c0eddc194bfc9b))

## [0.13.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.12.0...oxabl_vscode-v0.13.0) (2026-11-25)


### Features

* **cli:** oxabl skill, an agent skill that ships with the binary ([7d29bc9](https://github.com/oxabl-project/oxabl/commit/7d29bc97074c5a065cee0c11f72dd163b47092c3))
* **lsp:** semantic tokens for the names oxabl resolves ([0e04b4c](https://github.com/oxabl-project/oxabl/commit/0e04b4c154c2811773002c1c2dffe56c86a3151a))
* **vscode:** ABL snippets in the project's keyword case ([18102bd](https://github.com/oxabl-project/oxabl/commit/18102bdec3375d3e2b26c3f26336143578b9f169))
* **vscode:** command to install the agent skill in the workspace ([269d948](https://github.com/oxabl-project/oxabl/commit/269d948d3b341fac9a5d50bd484bce4a67e3a97d))
* **vscode:** the install agent skill command installs for the user ([1cc8585](https://github.com/oxabl-project/oxabl/commit/1cc8585d12a18f0d92c12fbf19bcaaae5f3b7502))


### Bug Fixes

* **cli:** skill install --force moves a foreign entry out of the skills folders ([e055b5f](https://github.com/oxabl-project/oxabl/commit/e055b5f0d5204d4e8e37e3aea836de8b2e8ec048))

## [0.12.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.11.0...oxabl_vscode-v0.12.0) (2026-11-24)


### Features

* **lsp:** dim inactive preprocessor regions ([cc57d5e](https://github.com/oxabl-project/oxabl/commit/cc57d5efd24bbb6b6880abc6276ec0f7460133f6))
* **lsp:** find references and the call hierarchy ([4fbab73](https://github.com/oxabl-project/oxabl/commit/4fbab733b91d8594a30071b5515bdd5b1cf73703))
* **lsp:** folding and selection ranges from the syntax tree ([39ffd97](https://github.com/oxabl-project/oxabl/commit/39ffd97cfc343ee634472870c8d676b42f5200de))
* **lsp:** highlight the other uses of the name under the cursor ([47df7a5](https://github.com/oxabl-project/oxabl/commit/47df7a5a62c4b76358ef6a7c45a4336014561736))
* **lsp:** hover with types, signatures, built-in docs and schema fields ([ca50283](https://github.com/oxabl-project/oxabl/commit/ca502838f6343f5f28a225df5e8b64020b304263))
* **lsp:** inlay hints for locks, index, buffer scope and transactions ([5358467](https://github.com/oxabl-project/oxabl/commit/535846717f49af4de07e31280201cd7f76de8cbd))
* **lsp:** related locations on unknown-value and handle-leak diagnostics ([2bd42ec](https://github.com/oxabl-project/oxabl/commit/2bd42ec174d6051e58327e78277516accbdb172b))
* **lsp:** schema browser for the configured .df files ([09e1661](https://github.com/oxabl-project/oxabl/commit/09e166179a76347d56d8e9b173d9e62f8e4865fb))
* **lsp:** show a routine's database effects on hover ([772b5c6](https://github.com/oxabl-project/oxabl/commit/772b5c6943c456e18f080cb1ab7bc6dc89550e62))


### Bug Fixes

* **lint:** read date constants as DATE, accept converted INITIAL constants, and place LINT0004 findings ([1baf226](https://github.com/oxabl-project/oxabl/commit/1baf226acce5ae3a89372a1b45835e3f28b9776b))
* **preprocessor:** end an include reference at the first } as the compiler does ([2072df5](https://github.com/oxabl-project/oxabl/commit/2072df58afae02cb78b1861afeeeda065d50ed7a))
* **vscode:** bound the nesting of comments and include references in the grammar ([66cb2f5](https://github.com/oxabl-project/oxabl/commit/66cb2f524d1f0f29e1084c25d00bbdb22b969751))
* **vscode:** lead the nested define match with a word boundary, not a look-behind ([96697e0](https://github.com/oxabl-project/oxabl/commit/96697e0983b5401c0f1a94129b5b2cf393532918))


### Performance Improvements

* **vscode:** lead keyword rules with a word boundary, not a look-behind ([27de1bb](https://github.com/oxabl-project/oxabl/commit/27de1bbf184cf053cea2e358b64a577c62ca4f66))

## [0.11.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.10.0...oxabl_vscode-v0.11.0) (2026-11-23)


### Features

* **lsp:** answer workspace/symbol from the workspace index ([c7f8f90](https://github.com/oxabl-project/oxabl/commit/c7f8f90b7c6dd18b66fc29a0cd311dfe6181aae5))
* **lsp:** answer workspace/symbol from the workspace index ([c6680be](https://github.com/oxabl-project/oxabl/commit/c6680bed6ececab2739fbe4e673660fe5953078c)), closes [#406](https://github.com/oxabl-project/oxabl/issues/406)
* **lsp:** go to definition and document links ([9a89c3d](https://github.com/oxabl-project/oxabl/commit/9a89c3d344cee9ac558d7a9218565496066da4d0))
* **lsp:** go to definition and document links ([1df981d](https://github.com/oxabl-project/oxabl/commit/1df981dfba85c1ffadd26219b36e402a881ef6ca)), closes [#407](https://github.com/oxabl-project/oxabl/issues/407) [#408](https://github.com/oxabl-project/oxabl/issues/408)
* **lsp:** inspect the expanded compilation unit of a file ([faa7bf8](https://github.com/oxabl-project/oxabl/commit/faa7bf81431e7bf794510fa1e95c10bfc6d8c985))
* **lsp:** inspect the expanded compilation unit of a file ([57e65b6](https://github.com/oxabl-project/oxabl/commit/57e65b61801d9a25f57f30c516adf3a0e02f766c)), closes [#169](https://github.com/oxabl-project/oxabl/issues/169)
* **lsp:** select an includer context for an open include ([18a621e](https://github.com/oxabl-project/oxabl/commit/18a621eca5d4de5eb875f3214ae0f319f06f33cc))
* **lsp:** select an includer context for an open include ([99a3291](https://github.com/oxabl-project/oxabl/commit/99a3291874d6628bfe9ae96d234fe7f82543dc1f)), closes [#168](https://github.com/oxabl-project/oxabl/issues/168)

## [0.10.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.9.0...oxabl_vscode-v0.10.0) (2026-11-20)


### Features

* ABL document outline, and no-setup defaults for the editor ([375b8c4](https://github.com/oxabl-project/oxabl/commit/375b8c4704d4de20e8104c188fb0b9b7d6f2f855))
* **vscode:** offer the oxabl CLI without an oxabl.toml ([4451768](https://github.com/oxabl-project/oxabl/commit/4451768b7cab5a28f654d1adbc0f6dfc538cbdb0))

## [0.9.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.8.0...oxabl_vscode-v0.9.0) (2026-11-18)


### Features

* **build:** r-code beside the source with [build].rcode = "beside-source" ([c4c88a7](https://github.com/oxabl-project/oxabl/commit/c4c88a7de0162dcf0a9fd792f699405125a2aa9d))
* **build:** r-code beside the source with [build].rcode = "beside-source" ([e317d75](https://github.com/oxabl-project/oxabl/commit/e317d758247fceab45b13d82891f9025b6d7bb04))
* **vscode:** build a root with r-code beside the source ([4c3473a](https://github.com/oxabl-project/oxabl/commit/4c3473abe43a6cd618c4c11da27e373217dafe50))

## [0.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.7.1...oxabl_vscode-v0.8.0) (2026-11-17)


### Features

* **build:** write a .gitignore into the directory that holds oxabl's output ([35150ca](https://github.com/oxabl-project/oxabl/commit/35150ca43b1a13855b2d2dc80825b3fa0a5d313a))
* onboarding polish: a .gitignore of oxabl's own, a first-build tooltip, notices once per workspace ([d6f7c24](https://github.com/oxabl-project/oxabl/commit/d6f7c242d7bd7c843fbe555883f060f9b3206eed))
* **vscode:** say in the tooltip that a first build takes several minutes ([a2bfd92](https://github.com/oxabl-project/oxabl/commit/a2bfd926768afe18ae1c10570c9f072bd0378a21))


### Bug Fixes

* **vscode:** show a warning about units without a key once per workspace ([cb2dad4](https://github.com/oxabl-project/oxabl/commit/cb2dad4dc42998670f31217d49d102d3cbbee620))

## [0.7.1](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.7.0...oxabl_vscode-v0.7.1) (2026-11-16)


### Bug Fixes

* **build:** report compiler warnings that have no position ([fbdbddc](https://github.com/oxabl-project/oxabl/commit/fbdbddc1f322da9bb0369644bd809c727a231689))
* **build:** report compiler warnings that have no position ([07daeae](https://github.com/oxabl-project/oxabl/commit/07daeaeec05176b50681a4f8c57e77d8b32ac944))

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.6.1...oxabl_vscode-v0.7.0) (2026-11-16)


### Features

* **vscode:** update a managed oxabl CLI with the extension's update check ([312afa2](https://github.com/oxabl-project/oxabl/commit/312afa2c9f4b19a162b8304e93c8846c11012894))
* **vscode:** update a managed oxabl CLI with the extension's update check ([52b4db4](https://github.com/oxabl-project/oxabl/commit/52b4db4f132401e0ea2e5859e3e1409279ab5566))

## [0.6.1](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.6.0...oxabl_vscode-v0.6.1) (2026-11-16)


### Bug Fixes

* **vscode:** keep the building tooltip still while units finish ([3538784](https://github.com/oxabl-project/oxabl/commit/353878461521743acf65b4364b52ce64a16f6465))
* **vscode:** keep the building tooltip still while units finish ([e8cb367](https://github.com/oxabl-project/oxabl/commit/e8cb36724dc4c013ed7f97a645ddbbdc50270bd5))

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.5.0...oxabl_vscode-v0.6.0) (2026-11-13)


### Features

* **build:** bind verification to the cache mode and pace schema checks by a time budget ([642c8ce](https://github.com/oxabl-project/oxabl/commit/642c8ce19cd43a2aa336bf61e88ef1d20244e268))
* **build:** bind verification to the cache mode and pace V2 by a time budget ([1ef6165](https://github.com/oxabl-project/oxabl/commit/1ef616561087ca27bdd69de0408313cd154745de))


### Bug Fixes

* **vscode:** show the workspace share that needs no compile in the status bar ([958a086](https://github.com/oxabl-project/oxabl/commit/958a086f9e70671c6d08abc7bcec93f7b9744746))
* **vscode:** show the workspace share that needs no compile in the status bar ([7f879e9](https://github.com/oxabl-project/oxabl/commit/7f879e9b7920a69187a5995fe889b295d49617fc))

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.4.1...oxabl_vscode-v0.5.0) (2026-11-13)


### Features

* **vscode:** warn when units have no compile key, and show the up-to-date units ([6ae98a6](https://github.com/oxabl-project/oxabl/commit/6ae98a60e236085e8d8165d285b155445295a8a5))
* **vscode:** warn when units have no compile key, and show the up-to-date units ([913c7f4](https://github.com/oxabl-project/oxabl/commit/913c7f4764442d0b988c0146a107970e1827139a))

## [0.4.1](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.4.0...oxabl_vscode-v0.4.1) (2026-11-13)


### Bug Fixes

* **vscode:** keep the build spinner turning while units finish ([95d6b5d](https://github.com/oxabl-project/oxabl/commit/95d6b5da9f8d8c883e380a4622d358d8ba93f5dc))
* **vscode:** keep the build spinner turning while units finish ([75d4a4c](https://github.com/oxabl-project/oxabl/commit/75d4a4cab979bb7a9a8c799f49531e416f22b753))

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.3.2...oxabl_vscode-v0.4.0) (2026-11-12)


### Features

* **vscode:** document the build loop and test it against a fake oxabl ([c36e010](https://github.com/oxabl-project/oxabl/commit/c36e01056a28b45a436e96ccd5e2b3d5b0f2505a))
* **vscode:** install the CLI and build on open and on save ([4064da5](https://github.com/oxabl-project/oxabl/commit/4064da5d45f75c72ba39ac9b5d55b197bc9fdec3))
* **vscode:** install the CLI and build on open and on save ([26c998a](https://github.com/oxabl-project/oxabl/commit/26c998a0cc1e4b67f803c29f9a3a9aab165cade3))


### Bug Fixes

* **vscode:** install the newest release over a managed binary that has no self-update ([122f0cb](https://github.com/oxabl-project/oxabl/commit/122f0cb900914dcc253626235e2e0ce606b679c5))

## [0.3.2](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.3.1...oxabl_vscode-v0.3.2) (2026-11-11)


### Bug Fixes

* **vscode:** a table named like an unreserved keyword is a name ([7b18ad9](https://github.com/oxabl-project/oxabl/commit/7b18ad931c08e3261c615a590c27e61a93328609))
* **vscode:** a table named like an unreserved keyword is a name ([b6e211a](https://github.com/oxabl-project/oxabl/commit/b6e211a649e50d7ed7a6fb431e5ca09146ca3888))

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.3.0...oxabl_vscode-v0.3.1) (2026-11-11)


### Bug Fixes

* **vscode:** show no message when the oxabl program is missing ([f092338](https://github.com/oxabl-project/oxabl/commit/f092338e93674f888f8e9aa4a0c3f27139cc5b46))
* **vscode:** show no message when the oxabl program is missing ([a429991](https://github.com/oxabl-project/oxabl/commit/a429991be14994eee105586ffa68773e251c080d))

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.2.0...oxabl_vscode-v0.3.0) (2026-11-11)


### Features

* **config:** turn diagnostics and formatting on or off in [workspace.features] ([5f9d715](https://github.com/oxabl-project/oxabl/commit/5f9d715a394471319298f6895077ba9179d408c1))
* **config:** turn diagnostics and formatting on or off in [workspace.features] ([55e57ec](https://github.com/oxabl-project/oxabl/commit/55e57ecef9141909908b7416593d21b983f70932))

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.1.0...oxabl_vscode-v0.2.0) (2026-11-10)


### ⚠ BREAKING CHANGES

* **workspace:** `SourcesConfig` gains the public fields `encoding` and `fallback_encoding`, and `PipelineConfig` gains the public field `decoding`. Code that builds either with a struct literal must set them.
* **workspace:** `SourcesConfig` has a new pub field, `root_relative_include_paths`; `PipelineConfig` has a new pub field, `root_relative_include_paths`; `IncludeContext` has a new pub field, `root_relative_paths`.
* **workspace:** SourcesConfig and PipelineConfig gain a pub root_extensions field.
* **index:** SourcesConfig and PipelineConfig gain a pub case_insensitive_lookup field.

### Features

* **build:** config overlay, effective config, and the wrapper guide ([df21e74](https://github.com/oxabl-project/oxabl/commit/df21e74656c08b87ee18828621f65e49e435b5f1))
* **build:** graph store, incremental refresh and oxabl build --plan ([50d3004](https://github.com/oxabl-project/oxabl/commit/50d3004216da610003c27a3a1430bdb97fdfcbe3))
* **build:** merge an overlay over oxabl.toml and print the effective configuration ([5d26d87](https://github.com/oxabl-project/oxabl/commit/5d26d877d70be0423690310fa05442d8405367f3))
* **build:** verify compile results and cache them in a local cache ([f87a7b0](https://github.com/oxabl-project/oxabl/commit/f87a7b04a2784c79dc74f621e993b3ec49b10f06))
* **build:** verify compile results and cache them in a local cache ([61ba98e](https://github.com/oxabl-project/oxabl/commit/61ba98e6b856bdc08bb5814bf09c090a9ca15010))
* **index:** add opt-in case-insensitive class and program lookup ([6b14dc8](https://github.com/oxabl-project/oxabl/commit/6b14dc808ed1118c3634eee3a59cd47f6f44afe9)), closes [#214](https://github.com/oxabl-project/oxabl/issues/214)
* **vscode:** ABL syntax highlighting, extension releases and self-update ([8ee30f8](https://github.com/oxabl-project/oxabl/commit/8ee30f8be3d7075224c756447efbfd932059caf9))
* **vscode:** ship a TextMate grammar and release the extension on its own ([de9d56b](https://github.com/oxabl-project/oxabl/commit/de9d56b6d35a9b343c5766b91de7cd5a554efa67))
* **vscode:** update the extension from GitHub Releases ([0db1ee8](https://github.com/oxabl-project/oxabl/commit/0db1ee84440da9531a247ae37e3130e98567c6c4))
* **workspace:** add the [build] tables, [workspace.sources].dlc and $DLC include path entries ([4dae3e6](https://github.com/oxabl-project/oxabl/commit/4dae3e69e8308fb3a2ccaf2982cc2f7339a5b62e))
* **workspace:** make the root extension set configurable ([8994bb4](https://github.com/oxabl-project/oxabl/commit/8994bb4b21dc869b3c05be77310dd8324049b7e8)), closes [#143](https://github.com/oxabl-project/oxabl/issues/143)
* **workspace:** read source files in a configured encoding ([68164e3](https://github.com/oxabl-project/oxabl/commit/68164e3e46912235b76836838879080fc17f0869))
* **workspace:** search each root's own directory first with root_relative_include_paths ([1793dc7](https://github.com/oxabl-project/oxabl/commit/1793dc7d65eaba696cf115172a04422b2f5b061a))


### Bug Fixes

* **cli:** drop internal requirement tags from help and schema text ([f1d1dfc](https://github.com/oxabl-project/oxabl/commit/f1d1dfc6d93c4543f8da31cf3d5c7278bba7515a))
* **cli:** the schema lists every encoding the binary accepts ([791ada6](https://github.com/oxabl-project/oxabl/commit/791ada6192e3db1e11269985e08402efba2b808b))
* **cli:** user-facing gaps found while writing the user docs ([d34d5e7](https://github.com/oxabl-project/oxabl/commit/d34d5e790391fddecf68ced90ba79edd8c20e432))
* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **vscode:** a pending reload needs this profile's record and the folder on disk ([baf0dca](https://github.com/oxabl-project/oxabl/commit/baf0dca0e407a929fd6b07d136ddbb0cc4a7b1dd))
* **vscode:** an indented DO: or FINALLY: is a keyword, not a label ([a26559e](https://github.com/oxabl-project/oxabl/commit/a26559e19ae54dfedd8e4280069bd9c9c1aca2dc))
* **vscode:** decide a pending reload from this host's extensions folder ([ad12f50](https://github.com/oxabl-project/oxabl/commit/ad12f501150e4b7a435217bfd02740e0a378e6a5))
* **vscode:** harden the self-update after review ([ba97fbc](https://github.com/oxabl-project/oxabl/commit/ba97fbc95776aeec593332a7ad73cc831fa5fb2e))


### Performance Improvements

* **vscode:** bound the label rule's look-behind ([d54617b](https://github.com/oxabl-project/oxabl/commit/d54617b1a46ed040d0e2cdedc52b580874adc9e8))
* **vscode:** match every keyword category with one regex ([0dbf579](https://github.com/oxabl-project/oxabl/commit/0dbf579057c948ceeb66ef97100edc99bedbf8c7))
