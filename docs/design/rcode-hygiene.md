# R-code hygiene

Design for [#875](https://github.com/oxabl-project/oxabl/issues/875): lint rules for a file that the PROPATH hides, r-code with no source and r-code that is older than its inputs, and `oxabl clean`. All of it is static: it needs no OpenEdge and reads no r-code content. Status: accepted.

## Terms

| Term | Meaning |
|---|---|
| entry | One directory of the PROPATH of the project: `[workspace.sources].include_paths` in order, or the root when the list is empty. `$DLC` and `$LIB:` entries are not looked at. |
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

An entry is a directory relative to the root. No rule about r-code looks below it, and `clean` removes nothing below it. `$DLC` is always one, also when the list does not say so. The list has no globs. What keeps r-code from removal (a delivered directory, an installed path) is compared without case on every host: keeping one file too many is the safe side.

## Lint rules

The three rules are in the group `rcode` and are all `off` by default: a project with a customer layer in front of a base layer hides files on purpose. The project turns the group or one rule on, so the change is `feat(lint)` and no run that passes now fails.

The rules are about the project, not about one file, so they run once in `oxabl check` of a directory, after the files are walked, and only when one of them is on. With all three off, `check` makes no walk for them. The findings are those on files below the checked directory. `check` of one file, `--watch`, the editor and the MCP `check` tool do not run the rules. Each finding is at line 1 of the file that it names. They have the usual severity configuration, baseline, `--json` and suppression by configuration.

| Code | Name | The finding is on | Says |
|---|---|---|---|
| BL001 | `shadowed-file` | a source or an include file in a later entry | which earlier entry holds a file that hides it: the same name, or the r-code of that name |
| BL002 | `orphan-rcode` | a `.r` file | no source has its name, beside it or in any entry |
| BL003 | `stale-rcode` | a `.r` file | which input is newer |

**BL001.** Files with equal bytes are not reported: the hidden one changes nothing. A file that only `root_relative_include_paths` puts first is not reported, because a directory that overrides the shared one is the purpose of that setting. A unit that the build plan already skips as `shadowed-by` gets the same answer from the same code.

**BL002.** A `.r` file is an orphan only when all of these are true: it is below an entry, so its name is known; no source for its name is beside it or in an entry; no other file with its stem and an unknown extension is beside it or in an entry at that name; it is not below a delivered directory and not owned. With `root_relative_include_paths`, the entries of every source directory count. A `.r` file below no entry with no source beside it is not judged (`off-propath`): it can be the output of `COMPILE ... SAVE INTO`.

Two more doubts keep a `.r` file from being an orphan. When an entry of `include_paths` is not there or holds no file, no r-code is an orphan (`empty-entry`): the entry can be a share that is not mounted. When a source of the same file name is in another directory, and no source at all is beside the r-code, it is not judged (`source-elsewhere`): it can be the output of a compile into a directory that no entry names. R-code that a moved source left behind has other sources beside it, so it stays an orphan. A `$LIB:` entry gives no doubt: a procedure library holds r-code.

**BL003.** The source of a `.r` file is the one beside it, else the one of the first entry that has the name. Its inputs are the source and the include files that the analysis of the source reads, directly or not. The finding needs one input with a later modification time than the r-code. It is not judged, and gives no finding, when the analysis cannot name all the inputs: a source that is encrypted or cannot be read, a source of an extension that oxabl does not know, two sources that could be the one, an include that is not found or whose name is computed, a recovered parse, or a preprocessing that failed or lost text, also an analysis that panics. The schema and the classes that a unit uses are not inputs here: their times say nothing about the r-code, and the build's keys are the exact answer (`build-tool.md`).

Modification times are a heuristic. A checkout sets them to the time of the checkout, so committed r-code can read as stale, or stale r-code as current. The finding says "older than", which is what is known.

## `oxabl clean`

```text
oxabl clean [--stale] [--root <dir>] [--config-overlay <file>] [--json]    # lists, writes no file of the project
oxabl clean --remove [--root <dir>] [--config-overlay <file>] [--json]     # removes files of the last list
```

The overlay is the one of `oxabl build` (`--config-overlay`, or `OXABL_BUILD_OVERLAY`): a source that only the overlay names keeps its r-code.

Both take the build lock, so no build runs at the same time.

`clean` judges by itself: it works with the three rules off. It makes no call of `git`, so tracked r-code is like any other.

**List.** The candidates are the orphans (BL002) below the root. `--stale` adds the r-code below the root that is older than an input (BL003); it is not the default, because after a checkout the times say nothing. The output names each candidate with its reason, then the r-code that was not judged with the reason (`unknown-source`, `unresolved-include`, `parse-recovered`, `incomplete-preprocessing`, `off-propath`, `empty-entry`, `source-elsewhere`, `outside-root`, `link`, `not-unicode` for a name that the list cannot hold, `unreadable` for a candidate that cannot be read), then the counts. A `.r` file that would be a candidate only because its source is encrypted, unreadable or of an unknown extension is not judged, never a candidate. It writes the list to `<state>/clean.json`: whether `--stale` was given, and the path, the reason, the size, the modification time and the hash of each candidate.

**Remove.** `--remove` reads `clean.json` and judges the project again, with the `--stale` that the list records. `--stale` with `--remove` is a usage error. It removes a file only when all of these are true: the file is in the list; it is still a candidate for the listed reason; its size, time and hash are the listed ones; it is a regular file below the root once links in its folders are followed. It prints what it removed, what of the list it kept and why, and the new candidates that are not in the list, which it keeps. It deletes the list. With no list it removes nothing and exits 2.

So `clean` never removes a file that the user did not see, a source, r-code that it cannot judge, r-code outside the root, or owned r-code (the next build handles that one). It removes no directory.

Exit codes: 0 for a list or a removal with no error, also with candidates; 2 for a usage or configuration error; 3 when a file of the list, or the list itself, cannot be removed, or a build holds the lock. A list run removes the older list first, so a run that fails leaves none. The lock is the workspace lock that every build takes first; `clean` needs no lock of the r-code directory, because it removes nothing from an owned one. A state directory that `clean` makes gets the `.gitignore` that a build writes.

## Code

The judgment is one module of `oxabl_build` (`hygiene`), which already has the PROPATH (`paths/propath.rs`), the file walk and the lock. It returns candidates, not-judged files and hidden files as data. `oxabl check` turns them into findings and `oxabl clean` into its list, so the two never disagree. The include closure comes from the analysis of each source that has r-code; a project with no `.r` file runs no analysis. `oxabl_lint` holds the three rule codes and their text only.

## Tests

Black box, through the binary, on synthetic trees: each rule with a case that fires and one that stays silent for each condition above; `clean` with a file added, changed and replaced by a link between the list and `--remove`; a delivered directory; an owned output directory. Times are set with `File::set_modified`, so no test waits or compares a clock.

## Alternatives

- **Read the compile time or the source CRC out of the r-code.** It would be exact, but the format is not documented.
- **`clean --remove` in one run.** The user would not have seen the list.
- **A digest of the list as an argument** (`--remove <digest>`) instead of `clean.json`. Stateless, but one new candidate would refuse the whole removal.
- **Remove shadowed sources.** A source is work of a person; BL001 only reports it.
