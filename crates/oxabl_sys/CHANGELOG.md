# Changelog

## [0.2.1](https://github.com/oxabl-project/oxabl/compare/oxabl_sys-v0.2.0...oxabl_sys-v0.2.1) (2026-12-25)


### Bug Fixes

* **build:** give each cache store its own directory on Windows, and make load-dependent tests wait for events ([#958](https://github.com/oxabl-project/oxabl/issues/958)) ([e047c99](https://github.com/oxabl-project/oxabl/commit/e047c99fb9e19a0a89bc15019b27bca622ae0e6b))
* **debug:** end or keep the AVM as asked, and refresh parameter hints ([#966](https://github.com/oxabl-project/oxabl/issues/966)) ([882af4a](https://github.com/oxabl-project/oxabl/commit/882af4a84113e8be8b67587e3bfdcd41e0f4c604))

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_sys-v0.1.0...oxabl_sys-v0.2.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))
