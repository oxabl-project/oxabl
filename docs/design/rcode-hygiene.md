# R-code hygiene

Design for [#875](https://github.com/oxabl-project/oxabl/issues/875): lint rules for a file that the PROPATH hides, r-code with no source and r-code that is older than its inputs, and `oxabl clean`. All of it is static: it needs no OpenEdge and reads no r-code content. Status: proposed.

## Terms

| Term | Meaning |
|---|---|
| entry | One directory of the PROPATH of the project: `[workspace.sources].include_paths` in order. `$DLC` and `$LIB:` entries are not looked at. |
| name | A file's path below an entry, as `RUN`, `{...}` and `USING` write it (`a/x.p`, `pkg/Foo.cls`). |
| r-code | A regular file whose name ends in `.r`. |
| source | A file that r-code can come from: the same name with `.p`, `.w`, `.cls` or an extension of `root_extensions`. |
| delivered directory | A directory that the project says holds r-code with no source by design. |
| owned | A directory or a path that `oxabl build` owns: a directory with the `.oxabl-output` marker, a path of `<state>/installed`. |

Two names are equal as the project finds files: without case when `case_insensitive_lookup` is on. The search for a source of a `.r` file always ignores case, because a wrong "no source" removes a file.

## Configuration

```toml
[workspace.sources]
rcode_only = ["lib/vendor", "$DLC"]   # delivered directories; default empty
```

An entry is a directory relative to the root. No rule about r-code looks below it, and `clean` removes nothing below it. `$DLC` is always one, also when the list does not say so. The list has no globs.

## Lint rules

The rules are about the project, not about one file, so they run once in `oxabl check` of a directory, after the files are walked. `check` of one file, `--watch`, the editor and the MCP `check` tool do not run them. Each finding is at line 1 of the file that it names. They have the usual severity configuration, baseline, `--json` and suppression by configuration.

| Code | Name | The finding is on | Says |
|---|---|---|---|
| BL001 | `shadowed-file` | a source or an include file in a later entry | which earlier entry holds a file that hides it: the same name, or the r-code of that name |
| BL002 | `orphan-rcode` | a `.r` file | no source has its name, beside it or in any entry |
| BL003 | `stale-rcode` | a `.r` file | which input is newer |

**BL001.** Files with equal bytes are not reported: the hidden one changes nothing. A file that only `root_relative_include_paths` puts first is not reported, because a directory that overrides the shared one is the purpose of that setting. A unit that the build plan already skips as `shadowed-by` gets the same answer from the same code.

**BL002.** A `.r` file is an orphan only when all of these are true: no source for its name is beside it or in an entry; no other file with its stem and an unknown extension is beside it; it is not below a delivered directory and not owned. With `root_relative_include_paths`, the entries of every source directory count.

**BL003.** The source of a `.r` file is the one beside it, else the one of the first entry that has the name. Its inputs are the source and the include files that the analysis of the source reads, directly or not. The finding needs one input with a later modification time than the r-code. It is not judged, and gives no finding, when the analysis cannot name all the inputs: an include that is not found or whose name is computed, a recovered parse, a failed preprocessing, or two sources that could be the one. The schema and the classes that a unit uses are not inputs here: their times say nothing about the r-code, and the build's keys are the exact answer (`build-tool.md`).

Modification times are a heuristic. A checkout sets them to the time of the checkout, so committed r-code can read as stale, or stale r-code as current. The finding says "older than", which is what is known.

## `oxabl clean`

```text
oxabl clean [--root <dir>] [--json]              # lists, writes no file of the project
oxabl clean --remove [--root <dir>] [--json]     # removes files of the last list
```

Both take the build lock, so no build runs at the same time.

**List.** The candidates are the BL002 and BL003 files below the root. The output names each one with its reason, then the r-code that was not judged with the reason (`unknown-source`, `unresolved-include`, `parse-recovered`, `outside-root`, `link`), then the counts. It writes the list to `<state>/clean.json`: the path, the reason, the size, the modification time and the hash of each candidate.

**Remove.** `--remove` reads `clean.json` and judges the project again. It removes a file only when all of these are true: the file is in the list; it is still a candidate; its size, time and hash are the listed ones; it is a regular file below the root once links in its folders are followed. It prints what it removed, what of the list it kept and why, and the new candidates that are not in the list, which it keeps. It deletes the list. With no list it removes nothing and exits 2.

So `clean` never removes a file that the user did not see, a source, r-code that it cannot judge, r-code outside the root, or owned r-code (the next build handles that one). It removes no directory.

Exit codes: 0 for a list or a removal with no error, also with candidates; 2 for a usage or configuration error; 3 when a file of the list cannot be removed.

## Code

The judgment is one module of `oxabl_build` (`hygiene`), which already has the PROPATH (`paths/propath.rs`), the file walk and the lock. It returns candidates, not-judged files and hidden files as data. `oxabl check` turns them into findings and `oxabl clean` into its list, so the two never disagree. The include closure comes from the analysis of each source that has r-code; a project with no `.r` file runs no analysis. `oxabl_lint` holds the three rule codes and their text only.

## Tests

Black box, through the binary, on synthetic trees: each rule with a case that fires and one that stays silent for each condition above; `clean` with a file added, changed and replaced by a link between the list and `--remove`; a delivered directory; an owned output directory. Times are set with `File::set_modified`, so no test waits or compares a clock.

## Alternatives

- **Read the compile time or the source CRC out of the r-code.** It would be exact, but the format is not documented.
- **`clean --remove` in one run.** The user would not have seen the list.
- **A digest of the list as an argument** (`--remove <digest>`) instead of `clean.json`. Stateless, but one new candidate would refuse the whole removal.
- **Remove shadowed sources.** A source is work of a person; BL001 only reports it.

## Open points

1. **Default severity.** Proposed: BL001 and BL002 `warn`, BL003 `off`, because of checkout times. A new default finding can turn a green `check` red (`feat(lint)!`).
2. **Where the rules run.** Proposed: only `oxabl check <dir>`. The alternative is that only `oxabl clean` reports r-code, and `check` has BL001 alone, so `check` stays free of binary files.
3. **Files tracked by git.** Proposed: `clean` treats them like others. The alternative is to keep tracked r-code unless a flag says otherwise; it needs `git`.
4. **`root_relative_include_paths`.** Proposed: BL001 ignores what they hide. The alternative is one finding for each source directory that overrides a shared name.
5. **Entries outside the root** (`../shared`). Proposed: BL001 looks at them; `clean` lists their r-code as `outside-root` and never removes it.
