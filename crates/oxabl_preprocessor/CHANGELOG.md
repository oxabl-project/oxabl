# Changelog

## [0.13.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.12.4...oxabl_preprocessor-v0.13.0) (2026-12-25)


### ⚠ BREAKING CHANGES

* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997))
* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987))
* **schema:** a project with two or more databases whose schema files map to two or more of them reads each database on its own. An unqualified name that two databases hold is ambiguous, and names in messages carry their database.

### Features

* **lint:** flow rules, hints on findings, and exact counts on routine lenses ([#972](https://github.com/oxabl-project/oxabl/issues/972)) ([23b218c](https://github.com/oxabl-project/oxabl/commit/23b218c792e0022516747bbd0b97b9a8236e3313))
* report reserved words used as names, and read and lex each include once ([#997](https://github.com/oxabl-project/oxabl/issues/997)) ([a01e209](https://github.com/oxabl-project/oxabl/commit/a01e209baafbe64448ea85a0eeb08f6da97728f6))
* **schema:** keep the tables of each database apart and resolve names as the compiler does ([#983](https://github.com/oxabl-project/oxabl/issues/983)) ([b35b21a](https://github.com/oxabl-project/oxabl/commit/b35b21ab5b7b3eae6b4b26c415c35e884daa4829))
* the API model of a workspace (oxabl doc), and faster strict checks and builds ([#1001](https://github.com/oxabl-project/oxabl/issues/1001)) ([910990e](https://github.com/oxabl-project/oxabl/commit/910990eced78010d78c6f8e13be63af635b88def))
* **vscode:** go to a transaction, and mark the moment an edit begins one ([#976](https://github.com/oxabl-project/oxabl/issues/976)) ([98b5e71](https://github.com/oxabl-project/oxabl/commit/98b5e7178f1e94422d95e5a161f52e80f3a787ae))
* **vscode:** transaction marks off by default, block header in sticky scroll, and four fixes ([#987](https://github.com/oxabl-project/oxabl/issues/987)) ([853adcf](https://github.com/oxabl-project/oxabl/commit/853adcf1a473e244e4c3c980239d8ea62a8e15e7))


### Bug Fixes

* read nested references, unseen qualifiers and the fields that forms name ([#964](https://github.com/oxabl-project/oxabl/issues/964)) ([b4049e0](https://github.com/oxabl-project/oxabl/commit/b4049e06f5b718dade836bd3814bc8c63c3ca06a))
* **schema:** find every statement that names a table, and read db.table as a record ([#960](https://github.com/oxabl-project/oxabl/issues/960)) ([be1ef9e](https://github.com/oxabl-project/oxabl/commit/be1ef9e3a117288ccfff33769729e49914efc329))


### Performance Improvements

* **check:** remove repeated work from check, the solvers and the lens search ([#995](https://github.com/oxabl-project/oxabl/issues/995)) ([643e37a](https://github.com/oxabl-project/oxabl/commit/643e37a327aef8d04073247caf59fe8c5f2610e0))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0
    * oxabl_ast bumped from 9.0.1 to 10.0.0
    * oxabl_workspace bumped from 7.0.0 to 8.0.0
  * dev-dependencies
    * oxabl_common bumped from 5.0.0 to 6.0.0

## [0.12.4](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.12.3...oxabl_preprocessor-v0.12.4) (2026-12-19)


### Bug Fixes

* **build:** give a compile key to units with macro-made includes, dead-branch includes and odd &IF conditions ([#923](https://github.com/oxabl-project/oxabl/issues/923)) ([fb6b210](https://github.com/oxabl-project/oxabl/commit/fb6b2102420bd9c377bb8b460a04f98fb0018911))
* **parser:** accept seven legal ABL forms that the parser rejected ([#925](https://github.com/oxabl-project/oxabl/issues/925)) ([0ecb64a](https://github.com/oxabl-project/oxabl/commit/0ecb64a67fec131c8afea9cdea0ca62eaa518b4c))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.1 to 5.0.0
    * oxabl_workspace bumped from 6.1.0 to 7.0.0

## [0.12.3](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.12.2...oxabl_preprocessor-v0.12.3) (2026-12-07)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 6.0.1 to 6.1.0

## [0.12.2](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.12.1...oxabl_preprocessor-v0.12.2) (2026-12-06)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 4.0.0 to 4.0.1
    * oxabl_ast bumped from 9.0.0 to 9.0.1
    * oxabl_workspace bumped from 6.0.0 to 6.0.1

## [0.12.1](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.12.0...oxabl_preprocessor-v0.12.1) (2026-12-03)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 3.0.0 to 4.0.0
    * oxabl_workspace bumped from 5.0.0 to 6.0.0

## [0.12.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.11.0...oxabl_preprocessor-v0.12.0) (2026-12-02)


### ⚠ BREAKING CHANGES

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

## [0.11.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.10.0...oxabl_preprocessor-v0.11.0) (2026-11-27)


### ⚠ BREAKING CHANGES

* **ast:** Identifier.name is a NameId, expression fields are ExprId or ExprList, and the analysis entry points take the program's AstPools.

### Performance Improvements

* **ast:** keep names and expressions in per-program pools ([#632](https://github.com/oxabl-project/oxabl/issues/632)) ([e6fbebd](https://github.com/oxabl-project/oxabl/commit/e6fbebd1ec47740059c1557fd5e3118a4818df6a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.6.0 to 2.0.0
    * oxabl_ast bumped from 7.0.0 to 8.0.0
    * oxabl_workspace bumped from 3.8.0 to 4.0.0

## [0.10.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.9.1...oxabl_preprocessor-v0.10.0) (2026-11-27)


### Features

* **lsp:** complete records, fields, RUN targets, include files and preprocessor names ([#546](https://github.com/oxabl-project/oxabl/issues/546)) ([6d30754](https://github.com/oxabl-project/oxabl/commit/6d30754e74636091f7c90fc981dd98b5e5b2823c))


### Bug Fixes

* **preprocessor:** fill {N} in a nested include reference inside an include ([6e7e30d](https://github.com/oxabl-project/oxabl/commit/6e7e30d841be0e5853b6626405a70ac6d437e89c))
* **preprocessor:** limit a named include argument to its own include ([#529](https://github.com/oxabl-project/oxabl/issues/529)) ([81e30dc](https://github.com/oxabl-project/oxabl/commit/81e30dc24fc389cc21883084dd72f87d9c55afa3))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.5.0 to 1.6.0
    * oxabl_ast bumped from 6.0.0 to 7.0.0
    * oxabl_workspace bumped from 3.7.1 to 3.8.0

## [0.9.1](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.9.0...oxabl_preprocessor-v0.9.1) (2026-11-25)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.4.0 to 1.5.0
    * oxabl_workspace bumped from 3.7.0 to 3.7.1

## [0.9.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.8.3...oxabl_preprocessor-v0.9.0) (2026-11-24)


### Features

* **lsp:** dim inactive preprocessor regions ([cc57d5e](https://github.com/oxabl-project/oxabl/commit/cc57d5efd24bbb6b6880abc6276ec0f7460133f6))
* **workspace:** detect XCODE-encrypted source and skip it with one message ([a07fa67](https://github.com/oxabl-project/oxabl/commit/a07fa6756fa4dafdd4e408ba36cce8815b90c854))


### Bug Fixes

* **preprocessor:** end an include reference at the first } as the compiler does ([2072df5](https://github.com/oxabl-project/oxabl/commit/2072df58afae02cb78b1861afeeeda065d50ed7a))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.1 to 1.4.0
    * oxabl_ast bumped from 5.0.0 to 6.0.0
    * oxabl_workspace bumped from 3.6.2 to 3.7.0

## [0.8.3](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.8.2...oxabl_preprocessor-v0.8.3) (2026-11-23)


### Bug Fixes

* **preprocessor:** long lines and runs of unclosed braces cost memory and time in line with the input ([322fc7b](https://github.com/oxabl-project/oxabl/commit/322fc7b9e4edfe2601d03060c3508b3b0e0eb81c))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.3.0 to 1.3.1
    * oxabl_workspace bumped from 3.6.1 to 3.6.2

## [0.8.2](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.8.1...oxabl_preprocessor-v0.8.2) (2026-11-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.2.2 to 1.3.0
    * oxabl_ast bumped from 4.0.0 to 5.0.0
    * oxabl_workspace bumped from 3.6.0 to 3.6.1

## [0.8.1](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.8.0...oxabl_preprocessor-v0.8.1) (2026-11-18)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.5.0 to 3.6.0

## [0.8.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.7.6...oxabl_preprocessor-v0.8.0) (2026-11-16)


### Features

* **build:** report how each class name resolves under per-directory PROPATHs ([3d96f1c](https://github.com/oxabl-project/oxabl/commit/3d96f1c262f17978a2273cf7f76f98bdd334b0a7))
* **build:** report how each class name resolves under per-directory PROPATHs ([171d2b0](https://github.com/oxabl-project/oxabl/commit/171d2b065ce539494abb252c78aac250a90c3b72))

## [0.7.6](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.7.5...oxabl_preprocessor-v0.7.6) (2026-11-13)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.4.0 to 3.5.0

## [0.7.5](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.7.4...oxabl_preprocessor-v0.7.5) (2026-11-12)


### Bug Fixes

* **preprocessor:** stop expanding at a limit of 32 MiB per file ([958fe45](https://github.com/oxabl-project/oxabl/commit/958fe45edf0555ea774c125e949af5c34b30263a))
* **preprocessor:** stop expanding at a limit of 32 MiB per file ([fbbe2ec](https://github.com/oxabl-project/oxabl/commit/fbbe2ec08e8e7b1e89c145052acea0edc25f186f)), closes [#337](https://github.com/oxabl-project/oxabl/issues/337)

## [0.7.4](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.7.3...oxabl_preprocessor-v0.7.4) (2026-11-11)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.3.0 to 3.4.0

## [0.7.3](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.7.2...oxabl_preprocessor-v0.7.3) (2026-11-06)


### Bug Fixes

* **parser:** accept WHILE before the counting loop, and {&name } ([f593e2d](https://github.com/oxabl-project/oxabl/commit/f593e2db26f11b35dc908188246fecc5f29d8e41))
* **parser:** accept WHILE before the counting loop, and {&name } ([d7b7e82](https://github.com/oxabl-project/oxabl/commit/d7b7e82ebc129d1e4129ef0b18d90a64fedce21f)), closes [#260](https://github.com/oxabl-project/oxabl/issues/260)
* **preprocessor:** split include arguments into words as the compiler does ([6911c59](https://github.com/oxabl-project/oxabl/commit/6911c5965084a74cbdafa59d9ffe7bcda686a6a8))
* **preprocessor:** split include arguments into words as the compiler does ([bdff1d7](https://github.com/oxabl-project/oxabl/commit/bdff1d79c22cf396b39ed07b76f3d6ce670e6544)), closes [#285](https://github.com/oxabl-project/oxabl/issues/285)


### Performance Improvements

* make the noisy preprocessor benchmarks deterministic ([8f93dec](https://github.com/oxabl-project/oxabl/commit/8f93dec385ce1e57f3adeaf42bbff922440ffdf5))
* **preprocessor:** count markers for the root source only ([1f39fa6](https://github.com/oxabl-project/oxabl/commit/1f39fa6daf87bf2a6f1523c02c68ab0c046e146c))
* **preprocessor:** reserve span nodes and sources up front ([0963811](https://github.com/oxabl-project/oxabl/commit/09638114a567ce36e870b0c3a78252ed2e3f10b4))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.2.1 to 1.2.2
    * oxabl_ast bumped from 3.0.0 to 4.0.0
    * oxabl_workspace bumped from 3.2.0 to 3.3.0

## [0.7.2](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.7.1...oxabl_preprocessor-v0.7.2) (2026-10-20)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.1.0 to 3.2.0

## [0.7.1](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.7.0...oxabl_preprocessor-v0.7.1) (2026-10-20)


### Bug Fixes

* **preprocessor:** read DEFINED as the AVM does and treat an empty &IF as false ([2185b3f](https://github.com/oxabl-project/oxabl/commit/2185b3ffd019c2562ff4424f4a020193e50f21cf))
* **preprocessor:** read DEFINED as the AVM does and treat an empty &IF as false ([bcc3de8](https://github.com/oxabl-project/oxabl/commit/bcc3de81e6d5473f682b91148e91c27f107f8dae))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 3.0.0 to 3.1.0

## [0.7.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.6.0...oxabl_preprocessor-v0.7.0) (2026-10-16)


### ⚠ BREAKING CHANGES

* **scope:** `oxabl_semantic::AnalysisContext` has a new public field, `elided_includes`, so a struct literal of it no longer compiles. Build it with `AnalysisContext::new` and `with_elided_includes`.
* **pipeline:** `PreprocessedFile` has a new pub field, `skipped_text`. `MAX_INCLUDE_DEPTH` is now public.
* **preprocessor:** `PreprocessedFile` has a new pub field, `skipped_includes`.

### Features

* **pipeline:** list class and program names in not-taken &IF branches and the closure of conditional includes ([6b153d6](https://github.com/oxabl-project/oxabl/commit/6b153d631c4c6e4750fa13cc740f14cc9dd203ed))
* **preprocessor:** carry include references in not-taken &IF branches ([b1057ac](https://github.com/oxabl-project/oxabl/commit/b1057ac88120afad1ce4d59acb2deb808a3fcc9e))
* **preprocessor:** record the references the expansion replaced with no text ([a188a23](https://github.com/oxabl-project/oxabl/commit/a188a230ca9ec01c8c83c0b5b51561a24f50e0d2))
* **scope:** strict-analysis M3: oxabl_scope, the LISTING harness, LK001-LK003 and TX001-TX005 ([d4779c9](https://github.com/oxabl-project/oxabl/commit/d4779c9f0ff420c55403a67b93c773dd24a4c6dd))


### Bug Fixes

* issue sweep 2 (downstream edges, parser members) ([430fc3b](https://github.com/oxabl-project/oxabl/commit/430fc3b3302699c55984b2bfc2cc78c265584406))
* **preprocessor:** keep an unresolved include in list position as text ([42b6893](https://github.com/oxabl-project/oxabl/commit/42b68931041033364791e84887f1e4af0c69028f)), closes [#108](https://github.com/oxabl-project/oxabl/issues/108)
* **preprocessor:** read a doubled quote in an include argument as one quote ([2d80ed1](https://github.com/oxabl-project/oxabl/commit/2d80ed15241694a2e5bd7622b1432253ec4a5cd1))
* **scope:** let an include that did not arrive between statements hide a write or a release ([5afe7fd](https://github.com/oxabl-project/oxabl/commit/5afe7fd02ac03eb367e9b5cf08318325605f2575))
* sweep of 25 open parser, semantic, lint and schema issues ([f01fcce](https://github.com/oxabl-project/oxabl/commit/f01fcce408f13c4c20050f712a683435b57a4a46))


### Performance Improvements

* **preprocessor:** step over plain text in one scan ([570c939](https://github.com/oxabl-project/oxabl/commit/570c93984d2536360bbaf5b94f38ee9026e7bcad))
* win back parser, resolve and preprocessor time ([07a6324](https://github.com/oxabl-project/oxabl/commit/07a63246bca88025c833fba6c96e3d003465a819))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.2.0 to 1.2.1
    * oxabl_ast bumped from 2.0.0 to 3.0.0
    * oxabl_workspace bumped from 2.0.0 to 3.0.0

## [0.6.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.5.2...oxabl_preprocessor-v0.6.0) (2026-10-14)


### ⚠ BREAKING CHANGES

* **index:** oxabl_index::DegradedReason, oxabl_index::Completeness and oxabl_preprocessor::TextLossKind are #[non_exhaustive]; an exhaustive match on any of them outside its crate no longer compiles.
* **preprocessor:** PreprocessedFile gains text_losses, UnresolvedInclude gains unterminated, and ExpandedFile gains text_losses.
* **preprocessor:** PipelineConfig gains the public preprocessor field.
* **preprocessor:** CollectedDiagnostics gains the public parse_recovered field.

### Features

* **index:** mark the degradation and text-loss enums non-exhaustive ([6999df2](https://github.com/oxabl-project/oxabl/commit/6999df2dc5410ed79b6d92da6240c0d07e08f449))
* **preprocessor:** answer the AVM's predefined names ([d996c49](https://github.com/oxabl-project/oxabl/commit/d996c49d821b7e086a4e0dfb691962e3f4c6bd8f)), closes [#216](https://github.com/oxabl-project/oxabl/issues/216)
* **preprocessor:** keep unreadable and nested unresolved includes as data ([b56cf8b](https://github.com/oxabl-project/oxabl/commit/b56cf8bb426ff6c6eb1fb983bdc0c8d6a0006085))
* **preprocessor:** record lost text, rescan define values and match braces by quote ([57c7152](https://github.com/oxabl-project/oxabl/commit/57c71523e62e3d89fb796d18f61d6c196d8de3f8))


### Bug Fixes

* **preprocessor:** apply only the globals an include defined or undefined ([aa38222](https://github.com/oxabl-project/oxabl/commit/aa3822225904c89edadfd798f7d10bb0f874ae0c))
* **preprocessor:** close the last silent branch choices in &IF evaluation ([5d9fc53](https://github.com/oxabl-project/oxabl/commit/5d9fc53be1ad38b960e3dbf06a070a4843cc154e))
* **preprocessor:** compare two strings as text and report a mixed comparison ([bf1d80e](https://github.com/oxabl-project/oxabl/commit/bf1d80e62fb5822138a16a4356207b1783192a2e))
* **preprocessor:** drop the comments of a define value when it is defined ([83b5d54](https://github.com/oxabl-project/oxabl/commit/83b5d54159efa8972484231afd65102d7ce2a4d2))
* **preprocessor:** evaluate DBTYPE, CONNECTED and LDBNAME from the listed databases ([223560c](https://github.com/oxabl-project/oxabl/commit/223560c095e31cf45d2a44db8012a74e9fda1dfa))
* **preprocessor:** evaluate the functions an &IF names, or say it guessed ([026e29e](https://github.com/oxabl-project/oxabl/commit/026e29e4fc9fff19a17ace4b872f2210d15129da))
* **preprocessor:** expand include references with whitespace inside the braces ([82f05de](https://github.com/oxabl-project/oxabl/commit/82f05dee1506581e02016358d2a747b7a6563f90)), closes [#209](https://github.com/oxabl-project/oxabl/issues/209)
* **preprocessor:** hold a global behind a scoped define made after it ([44bd2b6](https://github.com/oxabl-project/oxabl/commit/44bd2b658994505da2ba09fda44f41c0f4fa6d18))
* **preprocessor:** ignore the gaps of an operand a settled AND or OR never needed ([7cb4713](https://github.com/oxabl-project/oxabl/commit/7cb471302c15516e8ba061c5003dd7a0519a0f6a))
* **preprocessor:** keep a global define behind a scoped name or include argument instead of over it ([ba409a6](https://github.com/oxabl-project/oxabl/commit/ba409a6e861ac84dbbc1feb53d93a3a10c7879a8))
* **preprocessor:** model the unknown value of an &IF condition ([9637e30](https://github.com/oxabl-project/oxabl/commit/9637e30bbc2e35a17f677a192e06d546ffaf6054))
* **preprocessor:** read a define comment that spans lines to its close ([fb52456](https://github.com/oxabl-project/oxabl/commit/fb52456764aae62ee347732efc588e04f1a71653))
* **preprocessor:** restore a scoped origin when the global behind it is undefined ([8ff0593](https://github.com/oxabl-project/oxabl/commit/8ff059320c7c18533586fcee632528daa338c6a6))
* **preprocessor:** restore the copy-everything behaviour of PreprocVarTable::merge_globals and deprecate it ([5a4be34](https://github.com/oxabl-project/oxabl/commit/5a4be344211e64367f94b57a1ad98e0db608fa44))
* **preprocessor:** return the AVM's value of DEFINED for a global and a scoped define ([d36a14f](https://github.com/oxabl-project/oxabl/commit/d36a14ff8cc4c73f68e3f63b45084bc2cbe480ac))
* **preprocessor:** settle an AND or OR chain by its result, not by operand order ([a8e20d0](https://github.com/oxabl-project/oxabl/commit/a8e20d0b66a94fade1c08c913d4727fff6093f34))
* **preprocessor:** treat a database list inferred from schema files as partial ([c26de87](https://github.com/oxabl-project/oxabl/commit/c26de8751a8a8af649c800503e79f9c8e8eb7da1))
* **preprocessor:** treat LDBNAME and DBTYPE of DICTDB as a gap under an inferred database list ([4f9e563](https://github.com/oxabl-project/oxabl/commit/4f9e5635008d93acbf1433aa68e6e906f3fbf05c))


### Performance Improvements

* **preprocessor:** evaluate a condition without copying its text or cloning its tokens ([9f62a34](https://github.com/oxabl-project/oxabl/commit/9f62a34781f8b1cc1263e86561d295ad72c14def))
* **preprocessor:** find directive keywords without upper-casing the text ([2e0c989](https://github.com/oxabl-project/oxabl/commit/2e0c98994fb07cda6f2830e39800b9530a78c17d))
* **preprocessor:** hand a substituted value to the source list without cloning it ([597e3f2](https://github.com/oxabl-project/oxabl/commit/597e3f2e9bde85d6fd4f4b99e648a4f79d0a6775))
* **preprocessor:** keep whether the scan is emitting instead of recomputing it per byte ([f4684ce](https://github.com/oxabl-project/oxabl/commit/f4684ceb6b71d3ac17165257e8640d407d6aa927))
* **preprocessor:** move a define's value instead of copying it, and scan for comments by byte ([a4e047b](https://github.com/oxabl-project/oxabl/commit/a4e047bba311a0594ce464a9e96a3d28b9156c62))
* **preprocessor:** share the predefined names between runs ([1b4dd9b](https://github.com/oxabl-project/oxabl/commit/1b4dd9be5e59c3354e4318eac7da7f995a6c73dc))
* **preprocessor:** undo an include's variable changes instead of cloning the table ([ba533e1](https://github.com/oxabl-project/oxabl/commit/ba533e117b09b8fd2610fe48957a013d3fa39516))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.1.0 to 1.2.0
    * oxabl_ast bumped from 1.0.0 to 2.0.0
    * oxabl_workspace bumped from 1.0.3 to 2.0.0

## [0.5.2](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.5.1...oxabl_preprocessor-v0.5.2) (2026-09-21)


### Bug Fixes

* **preprocessor:** report a nested unresolvable include instead of dropping it ([#177](https://github.com/oxabl-project/oxabl/issues/177)) ([676dafe](https://github.com/oxabl-project/oxabl/commit/676dafe4f3b5b3dc1d98ed43342033f567a7f778))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 1.0.2 to 1.0.3

## [0.5.1](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.5.0...oxabl_preprocessor-v0.5.1) (2026-08-14)


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_workspace bumped from 1.0.1 to 1.0.2

## [0.5.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.4.0...oxabl_preprocessor-v0.5.0) (2026-08-12)


### Features

* answer who depends on this, and what must rebuild ([#164](https://github.com/oxabl-project/oxabl/issues/164)) ([9284e18](https://github.com/oxabl-project/oxabl/commit/9284e1887efb00788532209495108d750b1a97b8))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 1.0.0 to 1.1.0
    * oxabl_workspace bumped from 1.0.0 to 1.0.1

## [0.4.0](https://github.com/oxabl-project/oxabl/compare/oxabl_preprocessor-v0.3.1...oxabl_preprocessor-v0.4.0) (2026-08-04)


### Features

* auto-load oxabl.toml include paths + loud unresolvable-include diagnostic ([6447178](https://github.com/oxabl-project/oxabl/commit/64471788cd3436c8f62fe64b8f9b5d6684c03550))
* auto-load oxabl.toml include paths + loud unresolvable-include diagnostic ([bf346d8](https://github.com/oxabl-project/oxabl/commit/bf346d80b5e9d9b390a7fa3ffa4e38c6dbd7023f))
* **bench:** add preprocessor benchmark suite ([1e14fa7](https://github.com/oxabl-project/oxabl/commit/1e14fa77621a747518290e8ec9137bbaf154ccd8))
* **cli:** wire preprocessor into `oxabl check --preprocess` ([9870f98](https://github.com/oxabl-project/oxabl/commit/9870f98b21d29e4e07760457180e209376caf57a))
* **preprocessor:** add include file argument support (positional and named) ([2591eca](https://github.com/oxabl-project/oxabl/commit/2591eca22af18057ea2e0861c194666422917eb2))
* **preprocessor:** add MATCHES, BEGINS, and keyword operators to condition evaluator ([0bd1d19](https://github.com/oxabl-project/oxabl/commit/0bd1d194dcec92f3b21e25538734ac12ccbea6a5))
* **preprocessor:** add oxabl_preprocessor crate with include expansion, &IF evaluation, and variable tracking ([379389b](https://github.com/oxabl-project/oxabl/commit/379389b83afff049654ea586778b7b8974bde640))
* **preprocessor:** resolve dynamic include names like `{{&frame}.f …}` ([69deb29](https://github.com/oxabl-project/oxabl/commit/69deb2940b147b896dbe9f656028935bb24c8867))


### Bug Fixes

* ADM2 mid-line &IF ([#65](https://github.com/oxabl-project/oxabl/issues/65)) and xp-property BUFFER-FIELD path ([#66](https://github.com/oxabl-project/oxabl/issues/66)) ([#67](https://github.com/oxabl-project/oxabl/issues/67)) ([872c741](https://github.com/oxabl-project/oxabl/commit/872c7411bdd0d9d8a91a695993fbc390f159ebe6))
* allow '.' in preprocessor macro names for include-once guards ([#74](https://github.com/oxabl-project/oxabl/issues/74)) ([#75](https://github.com/oxabl-project/oxabl/issues/75)) ([9f9fd51](https://github.com/oxabl-project/oxabl/commit/9f9fd5193e30ea7d2ddded15305d38475d58476b))
* **check:** silence &MESSAGE noise and only surface error-level preprocessor diagnostics ([e04476f](https://github.com/oxabl-project/oxabl/commit/e04476f291d287e520e353c54e8a226c5b8252d9))
* eliminate unused-variable false positives from block-body parse errors ([#79](https://github.com/oxabl-project/oxabl/issues/79)) ([#80](https://github.com/oxabl-project/oxabl/issues/80)) ([e653c36](https://github.com/oxabl-project/oxabl/commit/e653c365373827ab7ec782776e987331732d8694))
* expand undefined {&macro} references to empty string ([3397101](https://github.com/oxabl-project/oxabl/commit/3397101f82cbf5cb405dd9c2a954c25896a4d403))
* **preprocessor:** downgrade missing-include from Error to Warning ([dc115dd](https://github.com/oxabl-project/oxabl/commit/dc115dddb121cb57b0f416405dbb5c96e681316e))
* **preprocessor:** handle multi-line include arguments and spaces around = ([f7dda13](https://github.com/oxabl-project/oxabl/commit/f7dda132c72dd770bf403a08ddd437df24f67993))
* **preprocessor:** handle whitespace after include name, surface diagnostics ([45ba132](https://github.com/oxabl-project/oxabl/commit/45ba132a5903c7cbbc511974f18d3bfc42329489))
* **preprocessor:** resolve named {&…} refs in define values at define time ([#121](https://github.com/oxabl-project/oxabl/issues/121)) ([84912cc](https://github.com/oxabl-project/oxabl/commit/84912cc004e6b7b95ff06043ce31570fdc6393a3))
* **preprocessor:** skip .i files in check command and preserve undefined refs ([1617ebe](https://github.com/oxabl-project/oxabl/commit/1617ebef94f54b1518187a993b2c2ea7b1fe552a))
* **preprocessor:** skip comment bodies when scanning for directives and includes ([b754eaf](https://github.com/oxabl-project/oxabl/commit/b754eaf13b4a060fb469ff0ed358444402407dd4))


### Dependencies

* The following workspace dependencies were updated
  * dependencies
    * oxabl_common bumped from 0.5.0 to 1.0.0
    * oxabl_ast bumped from 0.5.0 to 1.0.0
    * oxabl_workspace bumped from 0.4.0 to 1.0.0
