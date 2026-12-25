# Changelog

## [5.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v4.0.0...oxabl_wasm-v5.0.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* **lint:** code that builds `StatementKind::Class` or `StatementKind::Interface`, or matches them without `..`, must name the new fields.
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.

### Features

* **builtin:** built-in classes from a reflected catalog ([#872](https://github.com/oxabl-project/oxabl/issues/872)) ([3e4f393](https://github.com/oxabl-project/oxabl/commit/3e4f393a86942b21abb32f7214dac9b99161c9e8))
* **cli:** find unused code and stale r-code, and show the calls of a file ([#975](https://github.com/oxabl-project/oxabl/issues/975)) ([d1cd64b](https://github.com/oxabl-project/oxabl/commit/d1cd64bb80b8c3f944934ea81b88580a03cf3e86))
* doc comments in the editor, and images in the documentation view ([#1003](https://github.com/oxabl-project/oxabl/issues/1003)) ([403c6b6](https://github.com/oxabl-project/oxabl/commit/403c6b6ead0231c4a55a595fe6fc78bfa6d683bc))
* **lint:** classify sensitive database fields, and report where they leave the program ([#974](https://github.com/oxabl-project/oxabl/issues/974)) ([411eafc](https://github.com/oxabl-project/oxabl/commit/411eafc5d003dea6cf01a6b4968453fd18f2c97d))
* **lint:** flow rules, hints on findings, and exact counts on routine lenses ([#972](https://github.com/oxabl-project/oxabl/issues/972)) ([23b218c](https://github.com/oxabl-project/oxabl/commit/23b218c792e0022516747bbd0b97b9a8236e3313))
* **lint:** report ABL that compiles and then gives a wrong result, hangs or fails ([#994](https://github.com/oxabl-project/oxabl/issues/994)) ([451399b](https://github.com/oxabl-project/oxabl/commit/451399ba954efa9eb256d987e24c8b5668473b21))
* **lint:** report unsafe database writes and broken class contracts ([#971](https://github.com/oxabl-project/oxabl/issues/971)) ([09121a3](https://github.com/oxabl-project/oxabl/commit/09121a352e32ee53519985529f59b921a7b06c8b))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* **vscode:** show the transaction blocks of a file without moving code ([#953](https://github.com/oxabl-project/oxabl/issues/953)) ([bda9f78](https://github.com/oxabl-project/oxabl/commit/bda9f78ca2ae02de7eab803e73bde97671356f0b))


### Bug Fixes

* judge class names in headers and operands, and members of WinForms controls ([#963](https://github.com/oxabl-project/oxabl/issues/963)) ([216dd87](https://github.com/oxabl-project/oxabl/commit/216dd878b10a7c2ab4072166e56858543f046a9d))
* **parser:** parse the key-value, STATUS, SEEK, PAGE and READKEY statements, and take literal words as literals ([#991](https://github.com/oxabl-project/oxabl/issues/991)) ([58162bf](https://github.com/oxabl-project/oxabl/commit/58162bfc51e9cc6b8e189e581c2207262c099bba))


### Performance Improvements

* **check:** do less repeated work for the strict rules ([#998](https://github.com/oxabl-project/oxabl/issues/998)) ([b46ef24](https://github.com/oxabl-project/oxabl/commit/b46ef24d67483cc24ce404a0cb1ee9ee4c62cbf6))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 11.0.0 to 12.0.0
    * oxabl_pipeline bumped from 9.0.0 to 10.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 9.0.0 to 10.0.0

## [4.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v3.0.4...oxabl_wasm-v4.0.0) (2026-12-19)


### ⚠ BREAKING CHANGES

* **schema:** the daemon contract goes from 9 to 10. Public enums of oxabl_effects, oxabl_scope and oxabl_pipeline get new variants.

### Features

* **schema:** field effects, usage index, relations and the integrity rules ([#915](https://github.com/oxabl-project/oxabl/issues/915)) ([d34447c](https://github.com/oxabl-project/oxabl/commit/d34447c7ff42064937cba0d27d159152bd5c0c71))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 10.1.0 to 11.0.0
    * oxabl_pipeline bumped from 8.0.2 to 9.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 8.0.2 to 9.0.0

## [3.0.4](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v3.0.3...oxabl_wasm-v3.0.4) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 10.0.2 to 10.1.0
    * oxabl_pipeline bumped from 8.0.1 to 8.0.2
  * dev-dependencies
    * oxabl_pipeline bumped from 8.0.1 to 8.0.2

## [3.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v3.0.2...oxabl_wasm-v3.0.3) (2026-12-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 10.0.1 to 10.0.2
    * oxabl_pipeline bumped from 8.0.0 to 8.0.1
  * dev-dependencies
    * oxabl_pipeline bumped from 8.0.0 to 8.0.1

## [3.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v3.0.1...oxabl_wasm-v3.0.2) (2026-12-04)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 10.0.0 to 10.0.1

## [3.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v3.0.0...oxabl_wasm-v3.0.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 9.0.0 to 10.0.0
    * oxabl_pipeline bumped from 7.0.0 to 8.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 7.0.0 to 8.0.0

## [3.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v2.0.0...oxabl_wasm-v3.0.0) (2026-12-02)


### ⚠ BREAKING CHANGES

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

## [2.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.24...oxabl_wasm-v2.0.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 7.0.0 to 8.0.0
    * oxabl_pipeline bumped from 5.0.0 to 6.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 5.0.0 to 6.0.0

## [1.0.24](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.23...oxabl_wasm-v1.0.24) (2026-11-27)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 6.1.0 to 7.0.0
    * oxabl_pipeline bumped from 4.1.0 to 5.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 4.1.0 to 5.0.0

## [1.0.23](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.22...oxabl_wasm-v1.0.23) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 6.0.0 to 6.1.0
    * oxabl_pipeline bumped from 4.0.0 to 4.1.0
  * dev-dependencies
    * oxabl_pipeline bumped from 4.0.0 to 4.1.0

## [1.0.22](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.21...oxabl_wasm-v1.0.22) (2026-11-24)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.9.0 to 6.0.0
    * oxabl_pipeline bumped from 3.8.0 to 4.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.8.0 to 4.0.0

## [1.0.21](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.20...oxabl_wasm-v1.0.21) (2026-11-23)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.8.0 to 5.9.0
    * oxabl_pipeline bumped from 3.7.0 to 3.8.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.7.0 to 3.8.0

## [1.0.20](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.19...oxabl_wasm-v1.0.20) (2026-11-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.7.1 to 5.8.0
    * oxabl_pipeline bumped from 3.6.1 to 3.7.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.6.1 to 3.7.0

## [1.0.19](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.18...oxabl_wasm-v1.0.19) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.7.0 to 5.7.1

## [1.0.18](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.17...oxabl_wasm-v1.0.18) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.6.0 to 5.7.0
    * oxabl_pipeline bumped from 3.6.0 to 3.6.1
  * dev-dependencies
    * oxabl_pipeline bumped from 3.6.0 to 3.6.1

## [1.0.17](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.16...oxabl_wasm-v1.0.17) (2026-11-17)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.5.0 to 5.6.0
    * oxabl_pipeline bumped from 3.5.0 to 3.6.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.5.0 to 3.6.0

## [1.0.16](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.15...oxabl_wasm-v1.0.16) (2026-11-17)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.4.0 to 5.5.0

## [1.0.15](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.14...oxabl_wasm-v1.0.15) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.3.2 to 5.4.0
    * oxabl_pipeline bumped from 3.4.2 to 3.5.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.4.2 to 3.5.0

## [1.0.14](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.13...oxabl_wasm-v1.0.14) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.3.1 to 5.3.2

## [1.0.13](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.12...oxabl_wasm-v1.0.13) (2026-11-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.3.0 to 5.3.1

## [1.0.12](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.11...oxabl_wasm-v1.0.12) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.2.0 to 5.3.0
    * oxabl_pipeline bumped from 3.4.1 to 3.4.2
  * dev-dependencies
    * oxabl_pipeline bumped from 3.4.1 to 3.4.2

## [1.0.11](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.10...oxabl_wasm-v1.0.11) (2026-11-12)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.1.0 to 5.2.0
    * oxabl_pipeline bumped from 3.4.0 to 3.4.1
  * dev-dependencies
    * oxabl_pipeline bumped from 3.4.0 to 3.4.1

## [1.0.10](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.9...oxabl_wasm-v1.0.10) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 5.0.0 to 5.1.0
    * oxabl_pipeline bumped from 3.3.1 to 3.4.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.3.1 to 3.4.0

## [1.0.9](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.8...oxabl_wasm-v1.0.9) (2026-11-10)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 4.0.0 to 5.0.0
    * oxabl_pipeline bumped from 3.3.0 to 3.3.1
  * dev-dependencies
    * oxabl_pipeline bumped from 3.3.0 to 3.3.1

## [1.0.8](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.7...oxabl_wasm-v1.0.8) (2026-11-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 3.0.2 to 4.0.0
    * oxabl_pipeline bumped from 3.2.0 to 3.3.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.2.0 to 3.3.0

## [1.0.7](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.6...oxabl_wasm-v1.0.7) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 3.0.1 to 3.0.2
    * oxabl_pipeline bumped from 3.1.0 to 3.2.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.1.0 to 3.2.0

## [1.0.6](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.5...oxabl_wasm-v1.0.6) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 3.0.0 to 3.0.1
    * oxabl_pipeline bumped from 3.0.0 to 3.1.0
  * dev-dependencies
    * oxabl_pipeline bumped from 3.0.0 to 3.1.0

## [1.0.5](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.4...oxabl_wasm-v1.0.5) (2026-10-16)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 2.0.0 to 3.0.0
    * oxabl_pipeline bumped from 2.0.0 to 3.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 2.0.0 to 3.0.0

## [1.0.4](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.3...oxabl_wasm-v1.0.4) (2026-10-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 1.1.4 to 2.0.0
    * oxabl_pipeline bumped from 1.2.1 to 2.0.0
  * dev-dependencies
    * oxabl_pipeline bumped from 1.2.1 to 2.0.0

## [1.0.3](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.2...oxabl_wasm-v1.0.3) (2026-10-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 1.1.3 to 1.1.4
    * oxabl_pipeline bumped from 1.2.0 to 1.2.1
  * dev-dependencies
    * oxabl_pipeline bumped from 1.2.0 to 1.2.1

## [1.0.2](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.1...oxabl_wasm-v1.0.2) (2026-09-21)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 1.1.2 to 1.1.3
    * oxabl_pipeline bumped from 1.1.2 to 1.2.0
  * dev-dependencies
    * oxabl_pipeline bumped from 1.1.2 to 1.2.0

## [1.0.1](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v1.0.0...oxabl_wasm-v1.0.1) (2026-09-21)


### Bug Fixes

* analyze include roots as fragments ([#166](https://github.com/oxabl-project/oxabl/issues/166)) ([dba8a3c](https://github.com/oxabl-project/oxabl/commit/dba8a3cb0cdea9f753ae6e1161bd36aeb3014409))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 1.1.1 to 1.1.2
    * oxabl_pipeline bumped from 1.1.1 to 1.1.2
  * dev-dependencies
    * oxabl_pipeline bumped from 1.1.1 to 1.1.2

## [1.0.0](https://github.com/oxabl-project/oxabl/compare/oxabl_wasm-v0.1.2...oxabl_wasm-v1.0.0) (2026-08-14)


### ⚠ BREAKING CHANGES

* `SymbolTable::inherited_member_type` and `record_inherited_member_type` are removed; read `Symbol::data_type`.
* **pipeline:** `oxabl check` no longer reports parse conformance. It lints and reports formatting drift, and its --json shape has changed accordingly. The previous behaviour, report text, --json shape, and exit codes are available unchanged as `oxabl conformance`.
* **api:** `oxabl::parse`, `oxabl::analyze`, `oxabl::analyze_with_fs`, and `oxabl_formatter::format_source` are deprecated in favor of their `try_*` siblings. They still compile and behave identically; callers denying deprecation warnings will need to migrate or allow them.

### Features

* answer who depends on this, and what must rebuild ([#164](https://github.com/oxabl-project/oxabl/issues/164)) ([9284e18](https://github.com/oxabl-project/oxabl/commit/9284e1887efb00788532209495108d750b1a97b8))
* **api:** panic-safe parse, analyze, and format entry points, and browser crash recovery ([#135](https://github.com/oxabl-project/oxabl/issues/135)) ([2e87258](https://github.com/oxabl-project/oxabl/commit/2e8725842c6ed1266607b36023a6b58f4c289ad0))
* judge the cross-file population, and drain the top of the unmodelled-statement suppression ([#153](https://github.com/oxabl-project/oxabl/issues/153)) ([a1e03e6](https://github.com/oxabl-project/oxabl/commit/a1e03e6e1484ebd1bf3a7e6b194c74df8affbc4b))
* **pipeline:** one shared lint and format run behind every client ([#140](https://github.com/oxabl-project/oxabl/issues/140)) ([58d961e](https://github.com/oxabl-project/oxabl/commit/58d961e7d9b77e8887c78ee69580e60cc07f279f))
* **pipeline:** wire cross-file resolution into every client, and prove they agree ([#148](https://github.com/oxabl-project/oxabl/issues/148)) ([967331b](https://github.com/oxabl-project/oxabl/commit/967331bc7b4a0ae288dc5398a9f1c01d4be9278a))


### Bug Fixes

* **release:** publish workspace crates ([9a668c9](https://github.com/oxabl-project/oxabl/commit/9a668c90427d9ddd4caa7ce1df52f6a8003adfd6))
* resolve PR [#140](https://github.com/oxabl-project/oxabl/issues/140) review findings ([#141](https://github.com/oxabl-project/oxabl/issues/141)) ([dd0849e](https://github.com/oxabl-project/oxabl/commit/dd0849ea72d38ee68c404af1d2414b093ef64459))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl bumped from 1.1.0 to 1.1.1
    * oxabl_pipeline bumped from 1.1.0 to 1.1.1
  * dev-dependencies
    * oxabl_pipeline bumped from 1.1.0 to 1.1.1
