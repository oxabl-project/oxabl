# Changelog

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_dap-v0.3.0...oxabl_dap-v0.4.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))

### Features

* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* **debug:** launch a class method, and confirm include breakpoints only where the AVM stops ([#967](https://github.com/oxabl-project/oxabl/issues/967)) ([f18c050](https://github.com/oxabl-project/oxabl/commit/f18c0508985ff0314974797ba77bf1d1e7a66a96))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))


### Bug Fixes

* **dap:** connect to the AVM after it has started the wrapper ([#815](https://github.com/oxabl-project/oxabl/issues/815)) ([#970](https://github.com/oxabl-project/oxabl/issues/970)) ([a300523](https://github.com/oxabl-project/oxabl/commit/a300523aad87a4b4ca6974750223cb5f3b048414))
* **debug:** end or keep the AVM as asked, and refresh parameter hints ([#966](https://github.com/oxabl-project/oxabl/issues/966)) ([882af4a](https://github.com/oxabl-project/oxabl/commit/882af4a84113e8be8b67587e3bfdcd41e0f4c604))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_debug bumped from 0.3.0 to 0.4.0
    * oxabl_index bumped from 11.0.0 to 12.0.0
    * oxabl_semantic bumped from 11.0.0 to 12.0.0
    * oxabl_sys bumped from 0.2.0 to 0.2.1
    * oxabl_workspace bumped from 7.0.0 to 8.0.0

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_dap-v0.2.0...oxabl_dap-v0.3.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_debug bumped from 0.2.0 to 0.3.0
    * oxabl_sys bumped from 0.1.0 to 0.2.0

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
