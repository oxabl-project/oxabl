# Security rules

The `security` group holds rules about what a program may do to the database: switch off its triggers, write a metaschema table, or write a table that the project reserves for some of its programs. Issue #942 is the plan for the whole group, which also has sink, taint and reachability rules. This document records what the group does now.

## The group

- Every rule of the group is opt-in and in preview. `enable = ["security"]` turns the group on. `enable = ["strict"]` does not: a strict rule finds a defect in any program, and a security rule asks for a decision that the project has to make.
- One rule can be set alone, by code or name, as in every group.
- Every rule has a help text and a security severity in its metadata (`RuleMeta::help`, `RuleMeta::security_severity`). The severity is the value of the SARIF property `security-severity`: critical 9.5, high 8.0, medium 5.5, review 3.0. oxabl writes no SARIF yet (#904). `crates/oxabl/skill/references/rules.md` shows the value of each rule.
- Every rule reports at `warning` until it is measured on real code. A rule that reports at `error` and is often wrong makes every project that adopts it record thousands of findings first.

## Lessons that bind later rules

These come from the first attempt at the group (#942).

- Do not guess types from names. A web response found by its variable name gave most of the false positives of three rules. Use the class of the receiver that `oxabl_semantic` gives.
- Map every position of a finding, related locations too, from the expanded text to the source. A location that is not mapped points past the end of its file, or the finding is dropped.
- Test each sink through the `oxabl` binary. A finding that the library produces and the CLI drops is not reported.
- A project must be able to adopt the group without a baseline of thousands of findings. Measure a rule on real code before it gets a higher default severity, and give it silence conditions rather than guesses.
- A rule that the model cannot judge stays silent.
