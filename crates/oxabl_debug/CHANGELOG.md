# Changelog

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_debug-v0.3.0...oxabl_debug-v0.4.0) (2026-12-25)


### Features

* **debug:** launch a class method, and confirm include breakpoints only where the AVM stops ([#967](https://github.com/oxabl-project/oxabl/issues/967)) ([f18c050](https://github.com/oxabl-project/oxabl/commit/f18c0508985ff0314974797ba77bf1d1e7a66a96))


### Bug Fixes

* **debug:** end or keep the AVM as asked, and refresh parameter hints ([#966](https://github.com/oxabl-project/oxabl/issues/966)) ([882af4a](https://github.com/oxabl-project/oxabl/commit/882af4a84113e8be8b67587e3bfdcd41e0f4c604))

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_debug-v0.2.0...oxabl_debug-v0.3.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_debug-v0.1.0...oxabl_debug-v0.2.0) (2026-12-02)


### Features

* **dap:** debug include files and map paths between the editor and the AVM ([#744](https://github.com/oxabl-project/oxabl/issues/744)) ([e2a94f6](https://github.com/oxabl-project/oxabl/commit/e2a94f62c2bd19bf22b3113188d81165c6d290a1))
* **dap:** debug PASOE code, conditions and logpoints, set a variable, and read members by their plain name ([#817](https://github.com/oxabl-project/oxabl/issues/817)) ([78b654a](https://github.com/oxabl-project/oxabl/commit/78b654a0c72dcba7c8b355ad4c516e78937fa08f))
* **dap:** show the variables of a stopped program and evaluate references ([#738](https://github.com/oxabl-project/oxabl/issues/738)) ([05d1b8f](https://github.com/oxabl-project/oxabl/commit/05d1b8faeb5cd8323969d7c85abe803270c19339))
* **debug:** add oxabl debug-adapter for classic AVM sessions ([#733](https://github.com/oxabl-project/oxabl/issues/733)) ([fc04ee2](https://github.com/oxabl-project/oxabl/commit/fc04ee28ecbdfc70985c726168e567d4b7224ee0))
* **debug:** add the classic AVM debug protocol client ([#721](https://github.com/oxabl-project/oxabl/issues/721)) ([8c04ef1](https://github.com/oxabl-project/oxabl/commit/8c04ef1b184bceb0ca86f10fca57f4b28b051574))
