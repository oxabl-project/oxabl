# Changelog

## [0.9.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.8.0...oxabl_daemon_protocol-v0.9.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945))

### Features

* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* **schema:** write, diff and check .df files, what-if, schema workers, .df references and rename ([#945](https://github.com/oxabl-project/oxabl/issues/945)) ([0feab92](https://github.com/oxabl-project/oxabl/commit/0feab92b20d63c7e3a3923eae0a7703243408fae))
* **vscode:** go to a transaction, and mark the moment an edit begins one ([#976](https://github.com/oxabl-project/oxabl/issues/976)) ([98b5e71](https://github.com/oxabl-project/oxabl/commit/98b5e7178f1e94422d95e5a161f52e80f3a787ae))
* **vscode:** show the transaction blocks of a file without moving code ([#953](https://github.com/oxabl-project/oxabl/issues/953)) ([bda9f78](https://github.com/oxabl-project/oxabl/commit/bda9f78ca2ae02de7eab803e73bde97671356f0b))


### Bug Fixes

* **daemon:** keep one daemon after an update, and keep its exit reason ([#962](https://github.com/oxabl-project/oxabl/issues/962)) ([0016b01](https://github.com/oxabl-project/oxabl/commit/0016b01643325de45c3762368100c9055204cf9d))
* **schema:** find every statement that names a table, and read db.table as a record ([#960](https://github.com/oxabl-project/oxabl/issues/960)) ([be1ef9e](https://github.com/oxabl-project/oxabl/commit/be1ef9e3a117288ccfff33769729e49914efc329))

## [0.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.7.0...oxabl_daemon_protocol-v0.8.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.
* **schema:** oxabl check lints the configured .df files under its path and a .df file named on the command line, so a project with such a file can get new findings and a new exit code. The daemon contract goes from 8 to 9.

### Features

* **schema:** .df files as a language, the .df rules and the schema tree from the daemon ([#908](https://github.com/oxabl-project/oxabl/issues/908)) ([40c7494](https://github.com/oxabl-project/oxabl/commit/40c7494f1e9c5b5cbe8070d343e96aac555ac2fd))
* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.6.0...oxabl_daemon_protocol-v0.7.0) (2026-12-03)


### ⚠ BREAKING CHANGES

* **windows:** `WorkspaceConfig` in `oxabl_workspace` and the pipeline configuration in `oxabl_pipeline` gained a `dotnet` field, so code that builds these structs with a struct literal must set it. The VS Code extension no longer updates itself from GitHub: install it from the Visual Studio Marketplace or Open VSX, which update it; the command `oxabl.checkForUpdates` is removed, and `oxabl.updates` now controls only the update of a managed CLI.

### Features

* **windows:** run oxabl natively on Windows ([#818](https://github.com/oxabl-project/oxabl/issues/818)) ([e1d6358](https://github.com/oxabl-project/oxabl/commit/e1d63580658669d2ed93ecd578494d15e8197dd1))

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.5.0...oxabl_daemon_protocol-v0.6.0) (2026-12-02)


### ⚠ BREAKING CHANGES

* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708))

### Features

* **mcp:** an MCP server over the daemon for coding agents ([#683](https://github.com/oxabl-project/oxabl/issues/683)) ([09d5165](https://github.com/oxabl-project/oxabl/commit/09d5165443dbb0b5c87ba8556ca4d0b06c91ed3b))
* **vscode:** language model tools for agents ([#708](https://github.com/oxabl-project/oxabl/issues/708)) ([09c0908](https://github.com/oxabl-project/oxabl/commit/09c090804493e4792acd2066de13173c1aa376db))

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.4.1...oxabl_daemon_protocol-v0.5.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))

## [0.4.1](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.4.0...oxabl_daemon_protocol-v0.4.1) (2026-11-24)


### Bug Fixes

* **lsp:** replace a daemon of another build of the same version ([0285b5d](https://github.com/oxabl-project/oxabl/commit/0285b5d3d9ccff5e64d77956467e15691b3fcc6b))

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.3.0...oxabl_daemon_protocol-v0.4.0) (2026-11-18)


### ⚠ BREAKING CHANGES

* **daemon:** CONTRACT_VERSION is 5, because Registration has a new field. A contract 4 client and a contract 5 daemon refuse each other.

### Bug Fixes

* **daemon:** a registration names the daemon's build ([475b323](https://github.com/oxabl-project/oxabl/commit/475b3237d05090bdcd440724d35afd6c063c48a8))
* **daemon:** replace a daemon that outlived an upgrade ([d556c51](https://github.com/oxabl-project/oxabl/commit/d556c516cb2146066d3e557c89ac34cf1e19b1aa))

## [0.3.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.2.0...oxabl_daemon_protocol-v0.3.0) (2026-09-21)


### ⚠ BREAKING CHANGES

* **daemon:** CONTRACT_VERSION is 4. It is compared by exact value at the handshake and there is no negotiation window, so a client and a daemon built against different contract versions refuse to talk to each other. The daemon and every client of it must be rebuilt and deployed together.

### Bug Fixes

* **daemon:** close the registry's symlink hole and stop the probe taking the lock it tests ([#173](https://github.com/oxabl-project/oxabl/issues/173)) ([3fa0bc2](https://github.com/oxabl-project/oxabl/commit/3fa0bc2c402cab88218372fed7d9c3400148bc05))
* **daemon:** contract 4 is not compatible with contract 3 ([ec517b1](https://github.com/oxabl-project/oxabl/commit/ec517b16084504b8eac2657b0eb689449a7a82c3))
* **daemon:** move the socket and lock to the runtime directory, and key discovery on a canonical root ([#186](https://github.com/oxabl-project/oxabl/issues/186)) ([68c6a6f](https://github.com/oxabl-project/oxabl/commit/68c6a6f571013e47d694e7685de1ace222e3b7ce))
* **daemon:** shared session correctness, and the contract bump that covers the series ([#174](https://github.com/oxabl-project/oxabl/issues/174)) ([39bba72](https://github.com/oxabl-project/oxabl/commit/39bba72396c8c4a8b241056b91d44b776d068a31))

## [0.2.0](https://github.com/oxabl-project/oxabl/compare/oxabl_daemon_protocol-v0.1.0...oxabl_daemon_protocol-v0.2.0) (2026-08-14)


### Features

* the daemon session core, and the wire a client can afford ([#165](https://github.com/oxabl-project/oxabl/issues/165)) ([5184c04](https://github.com/oxabl-project/oxabl/commit/5184c0470ebe55c83241ef8c72a5976d4e6de235))
