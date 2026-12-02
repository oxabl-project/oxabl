:robot: I have created a release *beep* *boop*
---


<details><summary>oxabl_vscode: 0.16.0</summary>

## [0.16.0](https://github.com/oxabl-project/oxabl/compare/oxabl_vscode-v0.15.0...oxabl_vscode-v0.16.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl: 9.0.0</summary>

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl-v8.0.0...oxabl-v9.0.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl_analyze: 7.0.0</summary>

## [7.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_analyze-v6.0.0...oxabl_analyze-v7.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **check:** lex and parse an unexpanded root once for the format check and the analysis ([#648](https://github.com/oxabl-project/oxabl/issues/648)) ([d9981f8](https://github.com/oxabl-project/oxabl/commit/d9981f8b7112cac7becd879647466617f37156d6))
* **daemon:** lex and parse a buffer once for each revision ([#650](https://github.com/oxabl-project/oxabl/issues/650)) ([2f77c39](https://github.com/oxabl-project/oxabl/commit/2f77c3978c1edc904aba71fa37814986fa737098))
* fix fresh completion diff, finish [#630](https://github.com/oxabl-project/oxabl/issues/630) parser presizing, cache daemon pass config, and pre-fill NodeIndexVec ([#636](https://github.com/oxabl-project/oxabl/issues/636)) ([1d55278](https://github.com/oxabl-project/oxabl/commit/1d5527853d07ce13440452a3247dd453e71f1f27))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649)) ([ee0bbc3](https://github.com/oxabl-project/oxabl/commit/ee0bbc316e17d84fdf38b45f2b4dfdcace6c0caf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_lint bumped from 8.0.0 to 9.0.0
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_preprocessor bumped from 0.11.0 to 0.12.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
</details>

<details><summary>oxabl_ast: 9.0.0</summary>

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_ast-v8.0.0...oxabl_ast-v9.0.0) (2026-12-02)


###   BREAKING CHANGES

* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649))

### Features

* **lsp:** source actions to organize USINGs and strip AppBuilder markup ([#709](https://github.com/oxabl-project/oxabl/issues/709)) ([f8701a4](https://github.com/oxabl-project/oxabl/commit/f8701a4636fc649274ea7e375256be57a2cf77f5))


### Bug Fixes

* **parser:** give the name of an ACCUMULATE its own span ([#722](https://github.com/oxabl-project/oxabl/issues/722)) ([92a102a](https://github.com/oxabl-project/oxabl/commit/92a102adb6d072da45e6d8d065071e61d879fb30))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** make Expression Copy and intern names in a hash table of ids ([#643](https://github.com/oxabl-project/oxabl/issues/643)) ([b89fe4b](https://github.com/oxabl-project/oxabl/commit/b89fe4b0b97dabfac0172448a8c2cc181d700f0e))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* fix fresh completion diff, finish [#630](https://github.com/oxabl-project/oxabl/issues/630) parser presizing, cache daemon pass config, and pre-fill NodeIndexVec ([#636](https://github.com/oxabl-project/oxabl/issues/636)) ([1d55278](https://github.com/oxabl-project/oxabl/commit/1d5527853d07ce13440452a3247dd453e71f1f27))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649)) ([ee0bbc3](https://github.com/oxabl-project/oxabl/commit/ee0bbc316e17d84fdf38b45f2b4dfdcace6c0caf))
</details>

<details><summary>oxabl_bench: 0.1.3</summary>

### Dependencies


</details>

<details><summary>oxabl_build: 0.11.0</summary>

## [0.11.0](https://github.com/oxabl-project/oxabl/compare/oxabl_build-v0.10.0...oxabl_build-v0.11.0) (2026-12-02)


###   BREAKING CHANGES

* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **build:** compile views (listing, debug list, XREF, preprocess) and check syntax ([#691](https://github.com/oxabl-project/oxabl/issues/691)) ([da52980](https://github.com/oxabl-project/oxabl/commit/da5298038b0788db7254a09787351b624426d065))
* **build:** key encrypted units by the files they could read ([#719](https://github.com/oxabl-project/oxabl/issues/719)) ([4a02a38](https://github.com/oxabl-project/oxabl/commit/4a02a38e42a0dfc023b01ea328ab06959f617b39))
* **build:** run an optional startup program in each build worker ([#730](https://github.com/oxabl-project/oxabl/issues/730)) ([8954534](https://github.com/oxabl-project/oxabl/commit/895453431630d89c450bd842e167dcf4e3cc7b43))
* **release:** a Windows x86_64 binary and a PowerShell installer ([#689](https://github.com/oxabl-project/oxabl/issues/689)) ([b52fbc6](https://github.com/oxabl-project/oxabl/commit/b52fbc69778f66cf7ac841c1e39563f47f7bb3b8))
* **tools:** let agents build and read compile views ([#720](https://github.com/oxabl-project/oxabl/issues/720)) ([7264dab](https://github.com/oxabl-project/oxabl/commit/7264daba07b20037a50b65ca3d58d87a43f57e13))
* **vscode:** run a program and open the OpenEdge tools ([#726](https://github.com/oxabl-project/oxabl/issues/726)) ([d3bb0f2](https://github.com/oxabl-project/oxabl/commit/d3bb0f23fbc684ba469b2ff17a4198266d83bbdc))


### Bug Fixes

* **build:** plan a unit that no build compiled as new in every plan ([#732](https://github.com/oxabl-project/oxabl/issues/732)) ([1208f7b](https://github.com/oxabl-project/oxabl/commit/1208f7bb7db1a946a754edf43e07fdab93f5f83c))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_effects bumped from 0.4.0 to 0.5.0
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
</details>

<details><summary>oxabl_build_remote: 0.3.1</summary>

## [0.3.1](https://github.com/oxabl-project/oxabl/compare/oxabl_build_remote-v0.3.0...oxabl_build_remote-v0.3.1) (2026-12-02)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_build bumped from 0.10.0 to 0.11.0
</details>

<details><summary>oxabl_codegen: 0.11.0</summary>

## [0.11.0](https://github.com/oxabl-project/oxabl/compare/oxabl_codegen-v0.10.0...oxabl_codegen-v0.11.0) (2026-12-02)


### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))
</details>

<details><summary>oxabl_common: 3.0.0</summary>

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_common-v2.0.0...oxabl_common-v3.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** source actions to fix keyword case and expand abbreviations ([#690](https://github.com/oxabl-project/oxabl/issues/690)) ([55e75ca](https://github.com/oxabl-project/oxabl/commit/55e75cadc42fdb34008fc268f4f481a462a5b31d))
* **mcp:** an MCP server over the daemon for coding agents ([#683](https://github.com/oxabl-project/oxabl/issues/683)) ([09d5165](https://github.com/oxabl-project/oxabl/commit/09d5165443dbb0b5c87ba8556ca4d0b06c91ed3b))
* **release:** a Windows x86_64 binary and a PowerShell installer ([#689](https://github.com/oxabl-project/oxabl/issues/689)) ([b52fbc6](https://github.com/oxabl-project/oxabl/commit/b52fbc69778f66cf7ac841c1e39563f47f7bb3b8))
* **tools:** let agents build and read compile views ([#720](https://github.com/oxabl-project/oxabl/issues/720)) ([7264dab](https://github.com/oxabl-project/oxabl/commit/7264daba07b20037a50b65ca3d58d87a43f57e13))
* **vscode:** highlight the read-only side of a diff ([#725](https://github.com/oxabl-project/oxabl/issues/725)) ([e3d91bf](https://github.com/oxabl-project/oxabl/commit/e3d91bf70555e7875062127c65c0bb4f53b17ff4))


### Bug Fixes

* **lsp:** bound the wait for the daemon's initialize answer ([#661](https://github.com/oxabl-project/oxabl/issues/661)) ([fee5462](https://github.com/oxabl-project/oxabl/commit/fee5462fbdb0f5e9598b3c9b7a34d5edc6b1ebb9))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Performance Improvements

* **check:** lex and parse an unexpanded root once for the format check and the analysis ([#648](https://github.com/oxabl-project/oxabl/issues/648)) ([d9981f8](https://github.com/oxabl-project/oxabl/commit/d9981f8b7112cac7becd879647466617f37156d6))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
</details>

<details><summary>oxabl_daemon: 0.12.0</summary>

## [0.12.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon-v0.11.0...oxabl_daemon-v0.12.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** close out code completion: first base on open, budget and match tests ([#729](https://github.com/oxabl-project/oxabl/issues/729)) ([de20fd3](https://github.com/oxabl-project/oxabl/commit/de20fd3b321d261091a4f3ad93033e84e1952947))
* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))
* **lsp:** complete types after AS, NEW and INHERITS with the USING edit ([#678](https://github.com/oxabl-project/oxabl/issues/678)) ([109172e](https://github.com/oxabl-project/oxabl/commit/109172e10b6a683babc6b8bc6a1a8ff2b38465c5))
* **lsp:** fill the arguments of a call chosen from completion ([#621](https://github.com/oxabl-project/oxabl/issues/621)) ([e05a849](https://github.com/oxabl-project/oxabl/commit/e05a84915752a68d79b2a92a46e4dc0edf5fc7fc))
* **lsp:** rename symbol ([#724](https://github.com/oxabl-project/oxabl/issues/724)) ([2c59298](https://github.com/oxabl-project/oxabl/commit/2c59298e6b879509748f700fd07411c79144b3e5))
* **lsp:** source actions to organize USINGs and strip AppBuilder markup ([#709](https://github.com/oxabl-project/oxabl/issues/709)) ([f8701a4](https://github.com/oxabl-project/oxabl/commit/f8701a4636fc649274ea7e375256be57a2cf77f5))
* **mcp:** an MCP server over the daemon for coding agents ([#683](https://github.com/oxabl-project/oxabl/issues/683)) ([09d5165](https://github.com/oxabl-project/oxabl/commit/09d5165443dbb0b5c87ba8556ca4d0b06c91ed3b))
* **release:** a Windows x86_64 binary and a PowerShell installer ([#689](https://github.com/oxabl-project/oxabl/issues/689)) ([b52fbc6](https://github.com/oxabl-project/oxabl/commit/b52fbc69778f66cf7ac841c1e39563f47f7bb3b8))
* **tools:** let agents build and read compile views ([#720](https://github.com/oxabl-project/oxabl/issues/720)) ([7264dab](https://github.com/oxabl-project/oxabl/commit/7264daba07b20037a50b65ca3d58d87a43f57e13))
* **vscode:** add a documentation view with the page at the cursor ([#734](https://github.com/oxabl-project/oxabl/issues/734)) ([e2b6ce2](https://github.com/oxabl-project/oxabl/commit/e2b6ce24ed0100e44dc29ae6f5ae5d077dd82ea2))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708)) ([09c0908](https://github.com/oxabl-project/oxabl/commit/09c090804493e4792acd2066de13173c1aa376db))
* **vscode:** start one language server for each workspace folder ([#646](https://github.com/oxabl-project/oxabl/issues/646)) ([264452c](https://github.com/oxabl-project/oxabl/commit/264452c61ca124bdd8724a5f3787087df3d9be60)), closes [#633](https://github.com/oxabl-project/oxabl/issues/633)


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **build:** cut dev debuginfo and merge integration test binaries ([#652](https://github.com/oxabl-project/oxabl/issues/652)) ([0842ecd](https://github.com/oxabl-project/oxabl/commit/0842ecdf704d93ca96c196398912e3c1b761a12e))
* **daemon:** lex and parse a buffer once for each revision ([#650](https://github.com/oxabl-project/oxabl/issues/650)) ([2f77c39](https://github.com/oxabl-project/oxabl/commit/2f77c3978c1edc904aba71fa37814986fa737098))
* **daemon:** share the facts of a workspace pass across its threads and keep the file list ([#647](https://github.com/oxabl-project/oxabl/issues/647)) ([c44af58](https://github.com/oxabl-project/oxabl/commit/c44af589f375ce9e1ab9b9ad3ca6ca89ca8ce792))
* fix fresh completion diff, finish [#630](https://github.com/oxabl-project/oxabl/issues/630) parser presizing, cache daemon pass config, and pre-fill NodeIndexVec ([#636](https://github.com/oxabl-project/oxabl/issues/636)) ([1d55278](https://github.com/oxabl-project/oxabl/commit/1d5527853d07ce13440452a3247dd453e71f1f27))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 6.0.0 to 7.0.0
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_daemon_protocol bumped from 0.5.0 to 0.6.0
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
</details>

<details><summary>oxabl_daemon_protocol: 0.6.0</summary>

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.5.0...oxabl_daemon_protocol-v0.6.0) (2026-12-02)


###   BREAKING CHANGES

* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708))

### Features

* **mcp:** an MCP server over the daemon for coding agents ([#683](https://github.com/oxabl-project/oxabl/issues/683)) ([09d5165](https://github.com/oxabl-project/oxabl/commit/09d5165443dbb0b5c87ba8556ca4d0b06c91ed3b))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708)) ([09c0908](https://github.com/oxabl-project/oxabl/commit/09c090804493e4792acd2066de13173c1aa376db))
</details>

<details><summary>oxabl_dap: 0.2.0</summary>

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_dap-v0.1.0...oxabl_dap-v0.2.0) (2026-12-02)


### Features

* **dap:** debug include files and map paths between the editor and the AVM ([#744](https://github.com/oxabl-project/oxabl/issues/744)) ([e2a94f6](https://github.com/oxabl-project/oxabl/commit/e2a94f62c2bd19bf22b3113188d81165c6d290a1))
* **dap:** debug PASOE code, conditions and logpoints, set a variable, and read members by their plain name ([#817](https://github.com/oxabl-project/oxabl/issues/817)) ([78b654a](https://github.com/oxabl-project/oxabl/commit/78b654a0c72dcba7c8b355ad4c516e78937fa08f))
* **dap:** show the variables of a stopped program and evaluate references ([#738](https://github.com/oxabl-project/oxabl/issues/738)) ([05d1b8f](https://github.com/oxabl-project/oxabl/commit/05d1b8faeb5cd8323969d7c85abe803270c19339))
* **debug:** add oxabl debug-adapter for classic AVM sessions ([#733](https://github.com/oxabl-project/oxabl/issues/733)) ([fc04ee2](https://github.com/oxabl-project/oxabl/commit/fc04ee28ecbdfc70985c726168e567d4b7224ee0))
* **vscode:** debug ABL programs with oxabl debug-adapter ([#739](https://github.com/oxabl-project/oxabl/issues/739)) ([72faa4f](https://github.com/oxabl-project/oxabl/commit/72faa4f35f1c2295700e917e55a8cabd213b9344))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_debug bumped from 0.1.0 to 0.2.0
</details>

<details><summary>oxabl_debug: 0.2.0</summary>

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_debug-v0.1.0...oxabl_debug-v0.2.0) (2026-12-02)


### Features

* **dap:** debug include files and map paths between the editor and the AVM ([#744](https://github.com/oxabl-project/oxabl/issues/744)) ([e2a94f6](https://github.com/oxabl-project/oxabl/commit/e2a94f62c2bd19bf22b3113188d81165c6d290a1))
* **dap:** debug PASOE code, conditions and logpoints, set a variable, and read members by their plain name ([#817](https://github.com/oxabl-project/oxabl/issues/817)) ([78b654a](https://github.com/oxabl-project/oxabl/commit/78b654a0c72dcba7c8b355ad4c516e78937fa08f))
* **dap:** show the variables of a stopped program and evaluate references ([#738](https://github.com/oxabl-project/oxabl/issues/738)) ([05d1b8f](https://github.com/oxabl-project/oxabl/commit/05d1b8faeb5cd8323969d7c85abe803270c19339))
* **debug:** add oxabl debug-adapter for classic AVM sessions ([#733](https://github.com/oxabl-project/oxabl/issues/733)) ([fc04ee2](https://github.com/oxabl-project/oxabl/commit/fc04ee28ecbdfc70985c726168e567d4b7224ee0))
* **debug:** add the classic AVM debug protocol client ([#721](https://github.com/oxabl-project/oxabl/issues/721)) ([8c04ef1](https://github.com/oxabl-project/oxabl/commit/8c04ef1b184bceb0ca86f10fca57f4b28b051574))
</details>

<details><summary>oxabl_effects: 0.5.0</summary>

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_effects-v0.4.0...oxabl_effects-v0.5.0) (2026-12-02)


###   BREAKING CHANGES

* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **build:** compile views (listing, debug list, XREF, preprocess) and check syntax ([#691](https://github.com/oxabl-project/oxabl/issues/691)) ([da52980](https://github.com/oxabl-project/oxabl/commit/da5298038b0788db7254a09787351b624426d065))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_scope bumped from 0.4.0 to 0.5.0
  * dev-dependencies
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
</details>

<details><summary>oxabl_flow: 0.7.0</summary>

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_flow-v0.6.0...oxabl_flow-v0.7.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl_formatter: 5.0.0</summary>

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_formatter-v4.0.0...oxabl_formatter-v5.0.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl_handles: 0.5.0</summary>

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_handles-v0.4.0...oxabl_handles-v0.5.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl_index: 9.0.0</summary>

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_index-v8.0.0...oxabl_index-v9.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **lsp:** rename symbol ([#724](https://github.com/oxabl-project/oxabl/issues/724)) ([2c59298](https://github.com/oxabl-project/oxabl/commit/2c59298e6b879509748f700fd07411c79144b3e5))


### Bug Fixes

* **index:** count references in strings and split definitions, and document the unresolved include cost ([#679](https://github.com/oxabl-project/oxabl/issues/679)) ([262d6ff](https://github.com/oxabl-project/oxabl/commit/262d6ff274c351b45191e185befc4cf47c35fb2a))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* fix fresh completion diff, finish [#630](https://github.com/oxabl-project/oxabl/issues/630) parser presizing, cache daemon pass config, and pre-fill NodeIndexVec ([#636](https://github.com/oxabl-project/oxabl/issues/636)) ([1d55278](https://github.com/oxabl-project/oxabl/commit/1d5527853d07ce13440452a3247dd453e71f1f27))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_preprocessor bumped from 0.11.0 to 0.12.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
  * dev-dependencies
    * oxabl_schema bumped from 0.7.0 to 0.8.0
</details>

<details><summary>oxabl_lexer: 5.0.0</summary>

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lexer-v4.0.0...oxabl_lexer-v5.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Performance Improvements

* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)


### Dependencies

* The following workspace dependencies were updated
  * dev-dependencies
    * oxabl_common bumped from 2.0.0 to 3.0.0
</details>

<details><summary>oxabl_lint: 9.0.0</summary>

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lint-v8.0.0...oxabl_lint-v9.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lint:** report a method or function that can end without RETURN ([#674](https://github.com/oxabl-project/oxabl/issues/674)) ([e2f0381](https://github.com/oxabl-project/oxabl/commit/e2f03817122d3468cdfec7fe005a03f3755e83ce))


### Bug Fixes

* **parser:** read the record phrase options as the compiler does ([#675](https://github.com/oxabl-project/oxabl/issues/675)) ([6687ea3](https://github.com/oxabl-project/oxabl/commit/6687ea3d2501cade4e27be793cf9490447acf765))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** make Expression Copy and intern names in a hash table of ids ([#643](https://github.com/oxabl-project/oxabl/issues/643)) ([b89fe4b](https://github.com/oxabl-project/oxabl/commit/b89fe4b0b97dabfac0172448a8c2cc181d700f0e))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* **build:** cut dev debuginfo and merge integration test binaries ([#652](https://github.com/oxabl-project/oxabl/issues/652)) ([0842ecd](https://github.com/oxabl-project/oxabl/commit/0842ecdf704d93ca96c196398912e3c1b761a12e))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649)) ([ee0bbc3](https://github.com/oxabl-project/oxabl/commit/ee0bbc316e17d84fdf38b45f2b4dfdcace6c0caf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_effects bumped from 0.4.0 to 0.5.0
    * oxabl_flow bumped from 0.6.0 to 0.7.0
    * oxabl_handles bumped from 0.4.0 to 0.5.0
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_nulls bumped from 0.4.0 to 0.5.0
    * oxabl_scope bumped from 0.4.0 to 0.5.0
    * oxabl_semantic bumped from 8.0.0 to 9.0.0
  * dev-dependencies
    * oxabl_index bumped from 8.0.0 to 9.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_preprocessor bumped from 0.11.0 to 0.12.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
</details>

<details><summary>oxabl_lsp: 5.0.0</summary>

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_lsp-v4.0.0...oxabl_lsp-v5.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708))

### Features

* **build:** compile views (listing, debug list, XREF, preprocess) and check syntax ([#691](https://github.com/oxabl-project/oxabl/issues/691)) ([da52980](https://github.com/oxabl-project/oxabl/commit/da5298038b0788db7254a09787351b624426d065))
* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** close out code completion: first base on open, budget and match tests ([#729](https://github.com/oxabl-project/oxabl/issues/729)) ([de20fd3](https://github.com/oxabl-project/oxabl/commit/de20fd3b321d261091a4f3ad93033e84e1952947))
* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))
* **lsp:** complete types after AS, NEW and INHERITS with the USING edit ([#678](https://github.com/oxabl-project/oxabl/issues/678)) ([109172e](https://github.com/oxabl-project/oxabl/commit/109172e10b6a683babc6b8bc6a1a8ff2b38465c5))
* **lsp:** fill the arguments of a call chosen from completion ([#621](https://github.com/oxabl-project/oxabl/issues/621)) ([e05a849](https://github.com/oxabl-project/oxabl/commit/e05a84915752a68d79b2a92a46e4dc0edf5fc7fc))
* **lsp:** rename symbol ([#724](https://github.com/oxabl-project/oxabl/issues/724)) ([2c59298](https://github.com/oxabl-project/oxabl/commit/2c59298e6b879509748f700fd07411c79144b3e5))
* **lsp:** source actions to fix keyword case and expand abbreviations ([#690](https://github.com/oxabl-project/oxabl/issues/690)) ([55e75ca](https://github.com/oxabl-project/oxabl/commit/55e75cadc42fdb34008fc268f4f481a462a5b31d))
* **lsp:** source actions to organize USINGs and strip AppBuilder markup ([#709](https://github.com/oxabl-project/oxabl/issues/709)) ([f8701a4](https://github.com/oxabl-project/oxabl/commit/f8701a4636fc649274ea7e375256be57a2cf77f5))
* **mcp:** an MCP server over the daemon for coding agents ([#683](https://github.com/oxabl-project/oxabl/issues/683)) ([09d5165](https://github.com/oxabl-project/oxabl/commit/09d5165443dbb0b5c87ba8556ca4d0b06c91ed3b))
* **release:** a Windows x86_64 binary and a PowerShell installer ([#689](https://github.com/oxabl-project/oxabl/issues/689)) ([b52fbc6](https://github.com/oxabl-project/oxabl/commit/b52fbc69778f66cf7ac841c1e39563f47f7bb3b8))
* **tools:** let agents build and read compile views ([#720](https://github.com/oxabl-project/oxabl/issues/720)) ([7264dab](https://github.com/oxabl-project/oxabl/commit/7264daba07b20037a50b65ca3d58d87a43f57e13))
* **vscode:** add a documentation view with the page at the cursor ([#734](https://github.com/oxabl-project/oxabl/issues/734)) ([e2b6ce2](https://github.com/oxabl-project/oxabl/commit/e2b6ce24ed0100e44dc29ae6f5ae5d077dd82ea2))
* **vscode:** highlight the read-only side of a diff ([#725](https://github.com/oxabl-project/oxabl/issues/725)) ([e3d91bf](https://github.com/oxabl-project/oxabl/commit/e3d91bf70555e7875062127c65c0bb4f53b17ff4))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708)) ([09c0908](https://github.com/oxabl-project/oxabl/commit/09c090804493e4792acd2066de13173c1aa376db))
* **vscode:** start one language server for each workspace folder ([#646](https://github.com/oxabl-project/oxabl/issues/646)) ([264452c](https://github.com/oxabl-project/oxabl/commit/264452c61ca124bdd8724a5f3787087df3d9be60)), closes [#633](https://github.com/oxabl-project/oxabl/issues/633)


### Bug Fixes

* **lsp:** bound the wait for the daemon's initialize answer ([#661](https://github.com/oxabl-project/oxabl/issues/661)) ([fee5462](https://github.com/oxabl-project/oxabl/commit/fee5462fbdb0f5e9598b3c9b7a34d5edc6b1ebb9))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **build:** cut dev debuginfo and merge integration test binaries ([#652](https://github.com/oxabl-project/oxabl/issues/652)) ([0842ecd](https://github.com/oxabl-project/oxabl/commit/0842ecdf704d93ca96c196398912e3c1b761a12e))
* **daemon:** lex and parse a buffer once for each revision ([#650](https://github.com/oxabl-project/oxabl/issues/650)) ([2f77c39](https://github.com/oxabl-project/oxabl/commit/2f77c3978c1edc904aba71fa37814986fa737098))
* **daemon:** share the facts of a workspace pass across its threads and keep the file list ([#647](https://github.com/oxabl-project/oxabl/issues/647)) ([c44af58](https://github.com/oxabl-project/oxabl/commit/c44af589f375ce9e1ab9b9ad3ca6ca89ca8ce792))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_analyze bumped from 6.0.0 to 7.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_daemon bumped from 0.11.0 to 0.12.0
    * oxabl_daemon_protocol bumped from 0.5.0 to 0.6.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
    * oxabl_build bumped from 0.10.0 to 0.11.0
  * dev-dependencies
    * oxabl_daemon bumped from 0.11.0 to 0.12.0
    * oxabl_analyze bumped from 6.0.0 to 7.0.0
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
</details>

<details><summary>oxabl_nulls: 0.5.0</summary>

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_nulls-v0.4.0...oxabl_nulls-v0.5.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl_parser: 8.0.0</summary>

## [8.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_parser-v7.0.0...oxabl_parser-v8.0.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl_pipeline: 7.0.0</summary>

## [7.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_pipeline-v6.0.0...oxabl_pipeline-v7.0.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl_preprocessor: 0.12.0</summary>

## [0.12.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.11.0...oxabl_preprocessor-v0.12.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))

### Bug Fixes

* **index:** count references in strings and split definitions, and document the unresolved include cost ([#679](https://github.com/oxabl-project/oxabl/issues/679)) ([262d6ff](https://github.com/oxabl-project/oxabl/commit/262d6ff274c351b45191e185befc4cf47c35fb2a))
* **preprocessor:** keep a known include argument after a global define below it ([#660](https://github.com/oxabl-project/oxabl/issues/660)) ([55e3e3a](https://github.com/oxabl-project/oxabl/commit/55e3e3a6ab93acecadd5bef86fdaa5f38192e5f3))
* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Performance Improvements

* **preprocessor:** find the trigger bytes with memchr ([#641](https://github.com/oxabl-project/oxabl/issues/641)) ([e3576dc](https://github.com/oxabl-project/oxabl/commit/e3576dcac4a9d885903b28e0284850918352dae3))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
</details>

<details><summary>oxabl_schema: 0.8.0</summary>

## [0.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_schema-v0.7.0...oxabl_schema-v0.8.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_workspace bumped from 4.0.0 to 5.0.0
</details>

<details><summary>oxabl_scope: 0.5.0</summary>

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_scope-v0.4.0...oxabl_scope-v0.5.0) (2026-12-02)


###   BREAKING CHANGES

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
</details>

<details><summary>oxabl_semantic: 9.0.0</summary>

## [9.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_semantic-v8.0.0...oxabl_semantic-v9.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))
* **ast:** the fields named above changed type, so every consumer of the AST must read them through the pools.
* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656))
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639))

### Features

* **lint:** quick fixes for diagnostics and oxabl check --fix ([#697](https://github.com/oxabl-project/oxabl/issues/697)) ([97129b4](https://github.com/oxabl-project/oxabl/commit/97129b4468feef2f6f50af19014aedd6f322a38a))
* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))
* **lsp:** complete types after AS, NEW and INHERITS with the USING edit ([#678](https://github.com/oxabl-project/oxabl/issues/678)) ([109172e](https://github.com/oxabl-project/oxabl/commit/109172e10b6a683babc6b8bc6a1a8ff2b38465c5))
* **lsp:** rename symbol ([#724](https://github.com/oxabl-project/oxabl/issues/724)) ([2c59298](https://github.com/oxabl-project/oxabl/commit/2c59298e6b879509748f700fd07411c79144b3e5))
* **lsp:** source actions to fix keyword case and expand abbreviations ([#690](https://github.com/oxabl-project/oxabl/issues/690)) ([55e75ca](https://github.com/oxabl-project/oxabl/commit/55e75cadc42fdb34008fc268f4f481a462a5b31d))


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* **semantic:** resolve members of a class variable defined in a DO block ([#669](https://github.com/oxabl-project/oxabl/issues/669)) ([7f2ec7a](https://github.com/oxabl-project/oxabl/commit/7f2ec7ab422f5afdbef5e488b4ee441aedbe144b))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **ast:** keep statements in a per-program pool ([#656](https://github.com/oxabl-project/oxabl/issues/656)) ([9d3190f](https://github.com/oxabl-project/oxabl/commit/9d3190f7a5e32ccadb30c4ce92a093a04472b385))
* **ast:** make Expression Copy and intern names in a hash table of ids ([#643](https://github.com/oxabl-project/oxabl/issues/643)) ([b89fe4b](https://github.com/oxabl-project/oxabl/commit/b89fe4b0b97dabfac0172448a8c2cc181d700f0e))
* **ast:** shrink statements and pool assign pairs and run arguments ([#663](https://github.com/oxabl-project/oxabl/issues/663)) ([168ae8f](https://github.com/oxabl-project/oxabl/commit/168ae8ff2d86775ade175d042529211057edd815))
* fix fresh completion diff, finish [#630](https://github.com/oxabl-project/oxabl/issues/630) parser presizing, cache daemon pass config, and pre-fill NodeIndexVec ([#636](https://github.com/oxabl-project/oxabl/issues/636)) ([1d55278](https://github.com/oxabl-project/oxabl/commit/1d5527853d07ce13440452a3247dd453e71f1f27))
* **lexer:** make Token a 12-byte Copy span and lex from bytes ([#639](https://github.com/oxabl-project/oxabl/issues/639)) ([f4e468c](https://github.com/oxabl-project/oxabl/commit/f4e468ca780c3c4cde278ad19ef34ee7af19855d)), closes [#503](https://github.com/oxabl-project/oxabl/issues/503)
* **semantic:** fold each name of a program once into a dense id ([#649](https://github.com/oxabl-project/oxabl/issues/649)) ([ee0bbc3](https://github.com/oxabl-project/oxabl/commit/ee0bbc316e17d84fdf38b45f2b4dfdcace6c0caf))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 8.0.0 to 9.0.0
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
  * dev-dependencies
    * oxabl_lexer bumped from 4.0.0 to 5.0.0
    * oxabl_parser bumped from 7.0.0 to 8.0.0
    * oxabl_schema bumped from 0.7.0 to 0.8.0
</details>

<details><summary>oxabl_wasm: 3.0.0</summary>

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v2.0.0...oxabl_wasm-v3.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))

### Features

* **lsp:** complete the attributes and methods of handles, system handles and built-in classes ([#684](https://github.com/oxabl-project/oxabl/issues/684)) ([6aabc24](https://github.com/oxabl-project/oxabl/commit/6aabc24d9901d62cf50984e4b78ea84eced71a36))
* **lsp:** complete types after AS, NEW and INHERITS with the USING edit ([#678](https://github.com/oxabl-project/oxabl/issues/678)) ([109172e](https://github.com/oxabl-project/oxabl/commit/109172e10b6a683babc6b8bc6a1a8ff2b38465c5))
* **lsp:** fill the arguments of a call chosen from completion ([#621](https://github.com/oxabl-project/oxabl/issues/621)) ([e05a849](https://github.com/oxabl-project/oxabl/commit/e05a84915752a68d79b2a92a46e4dc0edf5fc7fc))
* **wasm:** open a virtual project in the browser engine ([#651](https://github.com/oxabl-project/oxabl/issues/651)) ([d743cdb](https://github.com/oxabl-project/oxabl/commit/d743cdbe5f546e5b3d0a60bff6017023848f6a82))


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 8.0.0 to 9.0.0
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 6.0.0 to 7.0.0
</details>

<details><summary>oxabl_workspace: 5.0.0</summary>

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_workspace-v4.0.0...oxabl_workspace-v5.0.0) (2026-12-02)


###   BREAKING CHANGES

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834))

### Features

* **build:** key encrypted units by the files they could read ([#719](https://github.com/oxabl-project/oxabl/issues/719)) ([4a02a38](https://github.com/oxabl-project/oxabl/commit/4a02a38e42a0dfc023b01ea328ab06959f617b39))
* **build:** run an optional startup program in each build worker ([#730](https://github.com/oxabl-project/oxabl/issues/730)) ([8954534](https://github.com/oxabl-project/oxabl/commit/895453431630d89c450bd842e167dcf4e3cc7b43))
* **vscode:** run a program and open the OpenEdge tools ([#726](https://github.com/oxabl-project/oxabl/issues/726)) ([d3bb0f2](https://github.com/oxabl-project/oxabl/commit/d3bb0f23fbc684ba469b2ff17a4198266d83bbdc))
* **wasm:** open a virtual project in the browser engine ([#651](https://github.com/oxabl-project/oxabl/issues/651)) ([d743cdb](https://github.com/oxabl-project/oxabl/commit/d743cdbe5f546e5b3d0a60bff6017023848f6a82))


### Bug Fixes

* read tilde-quoted strings, subscripted field lists and XCODE files as the compiler does; narrow rename gaps; report unknown class types ([#834](https://github.com/oxabl-project/oxabl/issues/834)) ([d885c62](https://github.com/oxabl-project/oxabl/commit/d885c62ecbd85029656dc92afaeab54f5dce9e3d))
* v0.16.0 follow-ups, and rename skips files that oxabl cannot read ([#838](https://github.com/oxabl-project/oxabl/issues/838)) ([2be3cc5](https://github.com/oxabl-project/oxabl/commit/2be3cc588f86da7a40de8febc14c11f5f0ebce52))


### Performance Improvements

* **daemon:** share the facts of a workspace pass across its threads and keep the file list ([#647](https://github.com/oxabl-project/oxabl/issues/647)) ([c44af58](https://github.com/oxabl-project/oxabl/commit/c44af589f375ce9e1ab9b9ad3ca6ca89ca8ce792))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 2.0.0 to 3.0.0
    * oxabl_ast bumped from 8.0.0 to 9.0.0
</details>

---
This PR was generated with [Release Please](https://github.com/googleapis/release-please). See [documentation](https://github.com/googleapis/release-please#release-please).