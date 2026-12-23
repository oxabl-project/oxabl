# Quick fixes

A lint finding can carry fixes. A fix is a set of text edits that removes the
finding. `oxabl lsp` offers each fix as a code action of kind `quickfix`
(`textDocument/codeAction`). `oxabl check --fix` applies the preferred fix of
each finding and writes the file. `oxabl check --json` shows the fixes of each
finding.

The first fixes:

| Rule | Fix |
| --- | --- |
| `missing-no-undo` (TX006) | Add `NO-UNDO` to the definition |
| `unused-variable` (LINT0002) | Remove the `DEFINE VARIABLE` statement |
| `undefined-symbol` (LINT0001), a class name | Add `USING pkg.Name.` for the one class of that name, in the workspace or the built-in classes |
| `default-lock` (LK001) | Add `NO-LOCK`, or add `EXCLUSIVE-LOCK` (two fixes) |
| `missing-override` (CL010) | Add `OVERRIDE` to the method |
| `missing-interface-member` (CL008), `missing-abstract-member` (CL009) | Add a stub of the member (not preferred) |

## The rule that decides every case

**Fail closed.** A fix is offered only when oxabl knows that the edit changes
the text that it reads, and only that text. When oxabl does not know where the
text came from, what an `&IF` gives, or which class a name means, it offers no
fix. The finding stays, with its help line. A fix that oxabl is not sure of is
worse than no fix, because a person or a CI job applies it without reading it.

## Terms

| Term | Meaning |
| --- | --- |
| Fix | A title, one or more edits, a preferred flag, and the finding it belongs to. |
| Edit | A byte range of one file and the new text for it. An empty range is an insertion. |
| Anchor | For an insertion, the token that the insertion follows (or, at the start of a line, the token it comes before). |
| Own text | The bytes of the analysed file that the file itself writes. Text that an include writes, and text that the preprocessor makes (`{&name}` values, `{1}` arguments), is not own text. |
| Preferred fix | The fix that `--fix` applies. A finding has at most one. |
| Token guard | The check that the token stream after the edits is the token stream before them, with the intended change and nothing else. |

## The fix model

`oxabl_common` holds the model. `Diagnostic` gets one field.

```rust
pub struct Diagnostic {
    // ... the fields of today ...
    /// The fixes of this finding, preferred first. Empty for most findings.
    pub fixes: Vec<Fix>,
}

pub struct Fix {
    /// The text a client shows, for example "Add NO-UNDO".
    pub title: String,
    /// The edits, sorted by start, not overlapping.
    pub edits: Vec<Edit>,
    /// Whether `--fix` applies this fix and the editor marks it preferred.
    pub preferred: bool,
    /// What the edits must keep true before a client can see the fix.
    pub conditions: Vec<FixCondition>,
    /// A fix whose edits the pipeline makes, because the rule cannot see what
    /// they need. `edits` is empty until then. The pipeline fills the edits or
    /// drops the fix; no client sees a deferred fix.
    pub deferred: Option<Deferred>,
}

pub enum Deferred {
    /// Add `USING <the one class of this simple name>.` (see the `USING` fix).
    AddUsing { name: String },
}

pub struct Edit {
    /// While the rule runs: a span of the expanded text. After the collector:
    /// a span of the own text of one file (see "From expanded text to the file").
    pub span: FileSpan,
    /// The new text. Keywords are written in upper case; see "Keyword case".
    pub new_text: String,
    /// The statement or phrase that the edit changes, in the same coordinates.
    /// The collector checks it for elided references.
    pub statement: FileSpan,
}

pub enum FixCondition {
    /// No edit lies in an `&IF` branch, taken or not.
    OutsideConditionalBranch,
    /// No text in a branch that was not taken holds this word (case-insensitive,
    /// whole word), in the analysed file or in an include it reads.
    NotInSkippedText(String),
    /// The expansion lost no text (`missed_expansion` and `text_losses` are empty).
    WholeExpansion,
}
```

A file asks `NotInSkippedText` once for each finding and each fix that needs it. The collector reads the words of the skipped text once, on the first question, so the cost grows with the text plus the questions and not with their product. A word with a byte that is no part of a name is searched for in the text.

`Diagnostic::with_fix(fix)` adds a fix. A rule makes its fixes when it makes
the finding. Its edits are in the expanded text, as the span of the finding
is. A rule that cannot place an edit makes no fix. It never makes a fix with an
edit that it is not sure of.

A fix never changes the finding. The message, the span, the help line and the
severity stay as they are today. Only the new field is new.

The `title` is plain English with keywords in upper case. It does not change
with the keyword case of the project, so a test and a person can rely on it.

### Keyword case

A rule writes each keyword of `new_text` in upper case. The pipeline writes
them in the keyword case of the project (`[workspace.style] keyword_case`)
when it places the fix. A word with a lower-case letter is a name, and it
keeps its spelling, even when it is also a keyword (a method `Delete`):

- `uppercase`: upper case.
- `lowercase`: lower case.
- `preserve` (the default): the case of the first keyword of the statement
  that the edit changes (`Edit::statement`). When that keyword has no letter
  case (all lower case gives lower case, all upper case gives upper case, mixed
  case gives upper case), the nearest keyword before it. Else upper case.

This is the rule that completion uses (`completion/case.rs`). The fix code
reuses that function, so the two never disagree.

Names (a class name, a table name) keep their spelling.

### Line breaks

A rule writes a line break as `\n`. The pipeline writes the line break of the
file in its place: `\r\n` when the first line break of the file is `\r\n`,
else `\n`. A delete of whole lines takes the line break of the file with it,
whichever it is.

## From expanded text to the file

The collector in `oxabl_analyze` (`collect.rs`) maps the span of each finding
from the expanded text to the root file. It maps the edits of each fix in the
same pass, with stricter rules (1 to 6 below). Then `LintPipeline::collect` in
`oxabl_pipeline`, which every client calls, writes the keywords in the
project's case, fills a deferred fix, and runs rule 7. A fix with an edit that
does not map is dropped. The finding stays.

An edit maps when all of these are true:

1. The analysed file is a root, not a fragment. An include file that a client
   checks alone (`oxabl check` on a `.i`, an open `.i` in fragment mode) gets no
   fixes. An open include with a selected includer context
   (`docs/design/include-context.md`) gets no fixes.
2. Each byte that the edit replaces is own text of the root, in one chunk of
   the expansion (`ChunkOrigin::Root`). For an insertion, the anchor is own text
   of the root, in the same chunk as the insertion point. The anchor is the
   token of the expanded text that ends at the insertion point, else the token
   that starts there; with neither, the edit does not map.
3. The parse did not recover (`CollectedDiagnostics::parse_recovered` is
   false). A file with a `PARSE001` anywhere in its expansion gets no fixes.
4. The edit does not lie in an `&IF` branch whose state is `Undecided`.
5. No elided reference (`ExpandedFile::elided_offsets`) lies in
   `Edit::statement`. Such a reference can put text there, for example a
   `{&NOUNDO}` that a caller defines. Each byte of `Edit::statement` is own
   text of the root: an include or a `{&name}` value in the statement stops
   the fix, also when it arrives.
6. Each `FixCondition` of the fix holds.
7. The fix alone passes the token guard (below) on the root's own text.

Then the edit span is a span of the root file's own bytes, with the root's
`FileId`, and the keywords are in the project's case.

Rule 4 and the conditions `OutsideConditionalBranch` and `WholeExpansion` read
what the preprocessor knows of each `&IF` branch. The expansion records it only
with branch tracking (`LintPipeline::with_branch_tracking`). Without it they do
not hold, so the file gets no fixes. The language server always tracks the
branches. `oxabl check` tracks them with `--json` and with `--fix`,
because only those show fixes.

Rule 7 lexes the lines that the edits and their statements touch, not the
whole file, so a file with many findings does not lex its text once per fix. A
window that starts inside a comment or a string cannot pass: the tokens of the
new text are then not in the text after the edits.

A finding in an include (`include_origin`, `include_findings`) keeps its fixes
out: the collector drops them. A fix of v1 never edits an include file.

### A root file that another unit includes

The compiler lets a unit include a `.p` or a `.w` file. Then a fix changes
that unit too, and a variable that this file does not read can be read there.
oxabl checks this where it knows the includers:

- `oxabl check --fix` and `oxabl check --json` drop the fixes of a file that
  another root of the same run includes (the run reads the include list of
  every root it checks). They also drop the fixes of a file whose name is the
  file name of an include that a root of the run names and does not read: an
  include that does not resolve or cannot be read, or one in an `&IF` branch
  that is not taken.
- `oxabl lsp` drops them when the newest workspace pass of the daemon
  (`ReverseGraph::dependents`) shows an include edge to the file. When there is
  no workspace pass yet, the server does not wait for one.

A unit outside the run, or an include edge that is newer than the workspace
pass, is not seen. This is a known gap. An `.i` file, the usual include, never gets fixes
(rule 1).

## The token guard

The formatter's guard (`oxabl_formatter::guard`) compares the non-trivia token
stream of the input and the output. The fix guard uses the same comparison
(`tokens_equal`) with one change: it expects the tokens of the edits.

1. Lex the text before the edits. Each edit must start and end on a token
   boundary or in trivia (white space, a comment). An edit that cuts a token
   or a comment fails the guard.
2. Make the expected stream: the tokens before the edits, with the tokens in
   each replaced range taken out, and the tokens of each `new_text` put in at
   that place.
3. Lex the text after the edits. Its stream must equal the expected stream,
   token by token, with the formatter's rules (keywords by kind, literals by
   value, identifiers by text). The `END` and `END <type>` allowance of the
   formatter does not apply.
4. The literal TAB columns must not change (`literal_tab_columns`).

The guard runs for each fix alone, when the collector places it (rule 7). It
runs again in `--fix` for all the fixes of a file together.

## `oxabl check --fix`

`--fix` applies the preferred fix of each reported finding, file by file.
The fix phase is an analysis of its own, with branch tracking, that applies and
writes the files (`oxabl/src/check_fix.rs`, with the engine in
`oxabl_pipeline::fix::apply`). The ordinary analysis then runs on the files as
they are on disk, so the report below is the report of the fixed tree. A run
with `--fix` therefore analyses the tree twice.

### Which fixes

- Only findings that the run reports. A finding that `--baseline` hides is not
  fixed. A finding in an include file has no fix.
- Only preferred fixes. A finding with no preferred fix (the `default-lock`
  finding whose help names no lock) is not fixed.
- `--fix-only <RULE>` (by code or by kebab name, repeatable, comma-separated
  values too) limits the fixes to those rules. An unknown rule name is a usage
  error (exit 2). `--fix-only` without `--fix` is a usage error.
- `--fix` with `--no-lint`, `--update-baseline` or `--watch` is a usage error
  (exit 2).

### Several fixes in one file

1. Collect the preferred fixes of the file. Two fixes with the same edits
   (same spans, same text) count once. Two `USING` fixes for the same class
   are the same fix.
2. Drop each fix whose every edit lies in a range that another fix deletes
   (new text empty). Example: the `NO-UNDO` fix of a variable that the
   `unused-variable` fix removes.
3. Sort the edits by start. Insertions at the same offset keep the order of
   their findings in the file (by finding start, then by title).
4. If two edits overlap (one replaced byte in both, or an insertion strictly
   inside a replaced range), the file is not fixed: `two fixes change the same
   text`.
5. Apply the edits from the end of the file to the start, so no offset moves.
6. Run the token guard on the whole file with all edits. A failure: `the fixed
   text changes more than the fixes`.
7. Analyse the fixed text again, with the same configuration. The file is not
   fixed when its parse recovered (`the fixed text does not parse`) or when a
   finding that a fix removed is still there: same code, at the span the
   finding maps to after the edits (`a fixed finding is still reported`).
   Other findings may come and go: a `USING` can let a type check run that
   could not run before.
8. Read the file from disk again. If its bytes are not the bytes that the run
   read, the file is not fixed: `the file changed on disk during the run`.
9. Encode the text in the file's encoding (`[workspace.sources].encoding`,
   with the byte order mark of the original) and write it. An encoding error or
   a write error is a failure of the run (`failures` in JSON, exit 1).

**All apply or none.** A file is written only when every one of its fixes
passes steps 4 to 9. Otherwise the file stays as it is, byte for byte, and the
run says why. Other files are not affected.

`--fix` is one pass. A fix that makes a new fixable finding is not applied
again in the same run.

### What the run reports

The findings are those of the text on disk at the end of the run: the fixed
text for a written file, the old text for a file that was not fixed. The exit
code comes from those findings, as without `--fix`. The format channel checks
the fixed text.

Text output: one line on stderr for each file with fixes, before the findings.

```text
fixed src/order.p: 3 fixes
not fixed src/legacy.p: two fixes change the same text
```

`1 fix` in the singular.

JSON: the report has a `fix` object, only with `--fix`:

```json
"fix": {
  "fixed": [{ "path": "src/order.p", "fixes": 3 }],
  "not_fixed": [{ "path": "src/legacy.p", "reason": "two fixes change the same text" }]
}
```

### Test faults

As the other `OXABL-TEST-*` markers (`oxabl_common::panic_guard`), a source
with these markers changes the fix engine in builds with the test-only
`test-panics` feature, and does nothing in any other build:

- `OXABL-TEST-FAULT:fix.conflict`: the engine adds to the first fix of the
  file an edit that overlaps the edit of the second fix. Step 4 of "Several
  fixes in one file" refuses the file.
- `OXABL-TEST-FAULT:fix.guard`: the engine adds one `+` token at the end of the
  fixed text. Step 6 of that list refuses the file.
- `OXABL-TEST-PANIC:fix.apply`: the engine panics while it applies the fixes of
  the file. The panic is contained; the file is not written; the run reports
  an internal failure for it (`failures`, exit 1).
- `OXABL-TEST-HOLD:fix.write`: the engine waits (`HOLD_TIME`, or the
  milliseconds after `@`) before step 8 reads the file again, so a test can
  change the file in that time.

The markers act in the `--fix` engine only, not in the code action request.
The black-box tests use them to show the "all or none" rule, because no pair
of first fixes can overlap.

## JSON output of `oxabl check`

`version` goes from 5 to 6. A diagnostic row gets `fixes`, omitted when empty,
as `related` is:

```json
{
  "path": "src/order.p",
  "code": "TX006",
  "severity": "warning",
  "source": "lint",
  "message": "variable `iCount` is defined without NO-UNDO",
  "help": "Add `NO-UNDO` to the definition.",
  "span": { "start": 16, "end": 22 },
  "start": { "byte": 16, "line": 1, "column": 17 },
  "end": { "byte": 22, "line": 1, "column": 23 },
  "fixes": [
    {
      "title": "Add NO-UNDO",
      "preferred": true,
      "edits": [
        {
          "path": "src/order.p",
          "span": { "start": 33, "end": 33 },
          "start": { "byte": 33, "line": 1, "column": 34 },
          "end": { "byte": 33, "line": 1, "column": 34 },
          "new_text": " NO-UNDO"
        }
      ]
    }
  ]
}
```

- `span` and the positions use the coordinates of the diagnostic: bytes of the
  decoded text, 1-based lines, 1-based byte columns.
- `path` is spelled as the diagnostic's `path`. Each edit has its own `path`,
  so a later fix can edit a second file without a new schema.
- `preproc` rows and `include_diagnostics` rows have no `fixes`.
- The `fix` object is there only with `--fix`.

Compatibility: the change only adds keys. A reader that ignores unknown keys
reads version 6 as version 5. The baseline key does not read `fixes`, so a
baseline file stays valid.

## The code action request

`oxabl lsp` advertises

```json
"codeActionProvider": { "codeActionKinds": ["quickfix"], "resolveProvider": false }
```

and answers `textDocument/codeAction`:

1. When `context.only` is given and holds neither `quickfix` nor a prefix of
   it, the answer is `[]`.
2. The server takes the fixes that it kept when it published the diagnostics
   of the document (`oxabl_lsp/src/quick_fix.rs`). They are for one version of
   the text. A request for another version, because the text changed and the
   new findings are not published yet, gets `[]`: it never waits for an
   analysis, and never offers an edit for text that is gone. The client asks
   again when the new diagnostics arrive.
3. For each finding whose range touches the request range (an empty request
   range at the start or the end of a finding touches it), each fix becomes a
   code action:

   ```json
   {
     "title": "Add NO-UNDO",
     "kind": "quickfix",
     "diagnostics": [ <the finding as the server publishes it> ],
     "isPreferred": true,
     "edit": { ... }
   }
   ```

   `isPreferred` is there only for the preferred fix.
4. The edit is a `WorkspaceEdit`. When the client advertises
   `workspace.workspaceEdit.documentChanges`, it is `documentChanges` with one
   `TextDocumentEdit` whose `textDocument.version` is the version of the
   analysed text. Else it is `changes` with the document URI. Ranges are in the
   negotiated position encoding.
5. The actions are sorted by finding start, then in the order of the
   finding's fixes. A rule puts its preferred fix first; with no preferred
   fix, the rule's own order stays (`default-lock`: `NO-LOCK`, then
   `EXCLUSIVE-LOCK`).

A document that is not open answers `null`. An include file (rule 1) answers
`[]`. A request that the client cancels, or whose document changes before the
answer, answers as the other requests of the server do (`RequestCanceled`,
`ContentModified`).

### No `codeAction/resolve`

The edits come with the action. The first fixes are cheap: each is a few
tokens around the finding, found when the rule runs. The `USING` fix needs the
class listing, which the daemon keeps (see the `USING` fix): the request fills
the fix from the listing, and after the first listing a lookup is a map read.
So the code action request costs a conversion of positions. A resolve step would save nothing
and would add a second request in which the text can change. A later fix that
is costly to compute (#443) can add `resolveProvider: true` and put its edits
in `codeAction/resolve` with the document version in `data`; the model does
not change for that.

The client checks the version of `documentChanges`, so an action that the user
picks after an edit is refused by the editor and not applied to the wrong text.

## The first fixes

### Add `NO-UNDO` (TX006)

Title `Add NO-UNDO`, preferred. The edit inserts ` NO-UNDO` (a space, then the
keyword).

| Definition | Insertion point |
| --- | --- |
| `DEFINE VARIABLE x AS <type>`, `DEFINE VARIABLE x LIKE <field>` | After the last token of the type phrase: the data type keyword, or the field name of `LIKE` |
| `DEFINE INPUT PARAMETER p AS <type>` (each direction), `LIKE` too | The same |
| `DEFINE TEMP-TABLE tt` | After the table name |
| `DEFINE PROPERTY P AS <type>` | After the data type keyword |

Examples:

```abl
DEFINE VARIABLE iCount AS INTEGER INITIAL 5.        /* before */
DEFINE VARIABLE iCount AS INTEGER NO-UNDO INITIAL 5. /* after  */

DEFINE TEMP-TABLE ttItem FIELD ItemNum AS INTEGER.
DEFINE TEMP-TABLE ttItem NO-UNDO FIELD ItemNum AS INTEGER.
```

No fix when:

- the definition is `SHARED`, `NEW SHARED` or `NEW GLOBAL SHARED`: the
  producer and the consumers must change together (the rule's help says so);
- a temp-table header writes `UNDO`: the author asked for undo;
- the type phrase is not plain tokens: an `{&name}` or an `{include}` in it or
  after it in the statement (rules 2 and 5), or an `&IF` in the type (the rule
  does not report it);
- the fix cannot find the type phrase in the tokens of the statement (`AS` or
  `LIKE` after the name, then the type). Then it makes no fix.

### Add a lock (LK001)

Two fixes: `Add NO-LOCK` and `Add EXCLUSIVE-LOCK`. The edit inserts
` NO-LOCK` or ` EXCLUSIVE-LOCK` at the end of the record phrase: after its
last token (the table name, a field list, `OF <table>`, the `WHERE`
expression, `USE-INDEX <index>`), and before the parts of the statement that
are not in the record phrase (`NO-ERROR`, `BY`, `BREAK`, `WHILE`,
`TRANSACTION`, `ON`, `WITH`, `:`, `,`, `.` and the `)` of a `CAN-FIND`).

```abl
FIND FIRST Customer WHERE Customer.CustNum = 1 NO-ERROR.
FIND FIRST Customer WHERE Customer.CustNum = 1 NO-LOCK NO-ERROR.

FOR EACH Customer WHERE Customer.Balance > 0 BY Customer.Name:
FOR EACH Customer WHERE Customer.Balance > 0 NO-LOCK BY Customer.Name:

FOR EACH Customer NO-LOCK, EACH Order OF Customer:
FOR EACH Customer NO-LOCK, EACH Order OF Customer NO-LOCK:
```

When the record phrase writes `NO-WAIT`, the lock goes before it, because
`NO-WAIT` belongs to the lock.

The preferred fix follows the help line of the finding:

| The help says | Preferred |
| --- | --- |
| Nothing changes the record later: add `NO-LOCK` | `Add NO-LOCK` |
| The record is changed later: add `EXCLUSIVE-LOCK` | `Add EXCLUSIVE-LOCK` |
| Write the lock phrase the read needs | none: the editor shows both, `--fix` applies neither |

A `CAN-FIND` gets only `Add NO-LOCK`, preferred: ABL does not allow
`EXCLUSIVE-LOCK` in a `CAN-FIND`.

The scope model keeps where the lock goes in `RecordRead::phrase`, the span
from the start of the statement to that place. The scope collector finds it
from the tokens that it already scans for the lock phrase, not from the parser:
after the last token that follows the table name, cut before `NO-WAIT`,
`NO-PREFETCH`, `NO-ERROR`, `TRANSACTION`, the words that follow an `OPEN QUERY`
phrase (`MAX-ROWS`, `INDEXED-REPOSITION`, `QUERY-TUNING`) and the period or
colon that ends the statement or the block header. A colon in the middle of the
phrase is part of an expression (`o:Name`), so only the last token of the
statement can end it. No fix when the file does not show the text there (an
include or a `{&name}` may stand where a lock phrase would), and none for a
`GET`.

### Remove an unused variable (LINT0002)

Title ``Remove unused variable `name` ``, preferred. The edit deletes the
lines of the statement, with the line break at its end.

The fix is offered only when all of these are true:

- the symbol is a variable, not a parameter;
- its declaration is a `DEFINE VARIABLE` statement, or a `VAR` statement with
  one name;
- the statement starts a line (only white space before it) and ends one (only
  white space after its period). A comment on the same line stops the fix;
- in a class, the variable is `PRIVATE`, written or by default. A `PUBLIC`,
  `PROTECTED`, `PACKAGE-PRIVATE` or `PACKAGE-PROTECTED` variable can be read
  by another class;
- conditions `OutsideConditionalBranch`, `NotInSkippedText(name)` and
  `WholeExpansion`: another set of defines, or text that oxabl did not see,
  can read the variable;
- the file is not an include target of another unit (see above).

The deleted range runs from the start of the first line of the statement to
the start of the line after its last line. At the end of a file with no line
break after the statement, the range ends at the end of the file.

```abl
DEFINE VARIABLE iUsed AS INTEGER NO-UNDO.
DEFINE VARIABLE iUnused AS INTEGER NO-UNDO.
DISPLAY iUsed.
```

becomes

```abl
DEFINE VARIABLE iUsed AS INTEGER NO-UNDO.
DISPLAY iUsed.
```

A comment line above the statement stays.

### Add a `USING` (LINT0001)

Title ``Add `USING pkg.Name.` `` (the qualified name as the class header writes it), preferred.

**The finding.** `undefined-symbol` reports a class name that resolves to no class, with the reason `AbsentFromWorkspace`. The rule is the same as for every other name: the meaning is "this name is undefined", and the compiler rejects the same programs (OpenEdge 12.8): error 5638 (`Invalid datatype specified`) for a declared type, 12886 (`Could not find class or interface`) for a type that a built-in names, 12918 for a missing super class, 12937 for a missing interface of a class, and 16469 for a missing super interface. The rule reports the name at these places:

- the class of a `NEW Name()`;
- the names after `INHERITS` and `IMPLEMENTS` in a `CLASS` or `INTERFACE` header;
- the type that `CAST`, `TYPE-OF` or `GET-CLASS` names;
- the type of `DEFINE VARIABLE`, `DEFINE PARAMETER`, `DEFINE PROPERTY`, `DEFINE TEMP-TABLE ... FIELD`, `VAR`, `FUNCTION ... RETURNS`, `METHOD` (return and parameter types), `CATCH ... AS`, and the type arguments of a generic type;
- the name of a `USING` (a class that no file declares).

A name with a `.` is a qualified class name. It gets a finding and no fix. The compiler does not look in the package of the file, so a class of the package of the file needs its `USING` like any other.

The type of a `VAR` list is found from the statement of the whole list (the `VAR` keyword to the first name), because the statement of each name spans only its own text.

**Two spellings of one class.** The compiler answers a class name from the type it already loaded, whatever the case of the name. AVM fact (OpenEdge 12.8, Linux, `orders/Price-Rule.cls` declaring `CLASS orders.Price-Rule`): `DEFINE VARIABLE a AS orders.Price-Rule` then `DEFINE VARIABLE b AS orders.price-rule` compiles and runs. The wrong-case spelling first and then the right one fails with error 5638 on the first line, and the wrong-case spelling alone fails with 5638. So a spelling that differs only in case from a class that an earlier name of the compile resolved (also through the `INHERITS` chain) gives no finding. The same spelling before the right one, or alone, gives the finding.

**What stays silent.** The finding fails closed: oxabl reports a name only when no class of that name can exist. The rule keeps silent when:

- the class listing of the include paths is not complete (see "The class listing"): the walk met its file, directory or depth limit, a directory could not be listed, or a class file could not be read;
- a listed workspace directory holds r-code with no source of the same name beside it (`Name.r` with no `Name.cls`, `.p`, `.w` or `.v`): the compiler loads a class from r-code alone, and oxabl reads class files only. R-code that its source sits beside is the compile of that source and does not count;
- the workspace may name .NET assemblies: `-assemblies` in `[build.workers].command`, `[run].parameters` or `[run].command`, or in a parameter file that one of them names with `-pf`, or an `assemblies.xml` file in the workspace root. A parameter file is read through the configuration's file system, with bounds: a nesting depth of 8, 32 files, and 1 MiB for each file. The path of a `-pf` is relative to the workspace root. A file that cannot be read, a `-pf` with no path, and a file past a bound count as naming assemblies. The scan follows nested `-pf` words and skips `#` comments. The daemon stamps the parameter files, so a configuration that starts to name assemblies is read again. The configuration reads `assemblies.xml` through the same file system: the real disk for `oxabl check` and the daemon, the project's own file system for a client that has one (the browser);
- an entry of `[workspace.sources].include_paths` is one that oxabl cannot list: an undeclared `$LIB:<name>` procedure library (`.pl`), or a `$DLC` entry with no `dlc` directory. Oxabl does not read the member list of a procedure library, because no public description of the format is at hand to read it with a bound and a refusal for what it does not know. A `[workspace.libraries]` entry declares the packages of a `$LIB:<name>` library, so that library counts as listed: its packages are external, as under `[build.external_packages]`, and a name outside them can still be reported. A library with no declaration, or with an empty or blank package entry, stays unlisted;
- the file has a `USING ... FROM ASSEMBLY`;
- the name may be supplied by a library: a `USING pkg.*` of a namespace that ships with the AVM (`Progress.`, `OpenEdge.`, `System.`, `Microsoft.`), or a name under a prefix of `[build.external_packages]`. A `USING myapp.*` over a package that the complete listing covers does not silence a name;
- the name is a class that every file imports (`Progress.Lang.*`) or a built-in class that a `USING` or a qualified name reaches;
- the name is written by a preprocessor reference (`{&name}`, `{1}`), or an include that oxabl could not read comes before it;
- the file is an include opened alone: its includer may write the `USING`;
- the type is one of the two arms of an `&IF` type.

**Which clients report.** The findings that need a whole class listing carry `Diagnostic::needs_complete_class_listing`. The default is closed: a `LintPipeline` with no class catalog drops them, because it cannot know that a class is missing, and a client opts in when it has a listing.

- `oxabl check` (also with `--watch`, which makes a catalog for each pass) and `oxabl analyze` give `LintPipeline::with_class_catalog` a `oxabl_daemon::completion::WalkedCatalog`, which walks each include path entry on the calling thread the first time a finding asks for it and keeps the walk for the run. A run with no such finding walks nothing. The same catalog fills the `USING` fix.
- The `check` tool of `oxabl mcp` walks the include paths the same way, once for each call, after its analysis has dropped the snapshot (a tool never keeps a snapshot across a wait). It does not use the session's listing: a client that does not watch the files can have a listing that is a minute old, and an agent that has just written a class file expects the next call to see it. The walk stops, with an incomplete listing, when the call is cancelled (`WalkedCatalog::cancelled_by`).
- The language server and the tools that run over the session's database build their pipeline with `LintPipeline::with_deferred_class_listing`: the pipeline keeps the findings and the caller checks the listing. The gate (`crates/oxabl_lsp/src/listing_gate.rs`) runs on the analysis thread after the analysis. It reads the file system and the include path entries from the snapshot and drops the snapshot before it waits, up to 1.5 s, for each entry that has no list yet or whose list is stale (a walk is making it): a write to the database waits for every snapshot, so an edit must never wait for a walk. The gate is inside a panic guard, so the result is always sent. A listing that stopped at its limit, or a gate that failed, drops the findings for good. So does a question with more distinct entries than the session keeps (`MAX_ENTRIES`, 64): it lists the first 64, walks no other, and answers incomplete with nothing awaiting, so the gate gives `Short` and no wait is stored. Without this bound the question would remove its own entries and walk them again at each analysis. A question never removes an entry that it asked for itself. A write that cancels the gate's read of the entries is the same as a cancelled analysis: the result is dropped and the server analyses the buffer again. The gate of an include in a context reads no query, so no write cancels it. A listing that was still being made when the wait ended drops them for now: the analysis thread sends its result, with the entries it waited for, and ends. It parks no thread. The server keeps one wait for each open document (`Waits` in `listing_gate.rs`; a later result of the document replaces it or removes it, and a close removes it) and one notifier thread for each client connection (`Waits` belongs to the connection's server; the thread stays for the connection and wakes once each second to look for a server that has gone), which waits on the count of ended walks of `ClassListings` and sends one tick, so a burst of ended walks is one tick. On the tick the main loop analyses again each document whose wait is over: a walk ended since its analysis asked, and no walk runs now for its entries. An entry that the session does not keep has no walk: the new analysis asks again and starts it. So the findings return when the listing is ready, however long the walk takes, and the threads are at most one notifier for each client connection. A failed start of the notifier is logged once and is not tried again, and a failed start of an analysis thread is logged: the findings stay hidden until the next edit. A class file that is saved makes its listing stale, so it is the same case. The server registers no watch for r-code (a build writes thousands of files). A client that reports r-code created or deleted drops the listings it is under, and the server analyses every open buffer again; otherwise an entry whose walk saw r-code is walked again after 60 s, and any other entry after 10 minutes, so r-code that appears in a directory with none can keep a finding for that long. The analysis of an include in the context of its includer uses the same gate. The `oxabl/expandedUnit` view has no listing and shows none of these findings.
- `oxabl fix --organize-usings` and its code action defer too: they ask their own catalog whether the listing is whole before they add a `USING`.
- The library (`oxabl::analyze`) and any other caller that builds a `LintPipeline` with neither a catalog nor the deferral report none of them. The browser (`oxabl_wasm`) defers: the files of its project are the whole listing, so a class that no file holds is missing. Its file-less entry point has no search path and reports none.

The parity table holds what a client with a whole listing reports. `a_pipeline_with_no_class_catalog_drops_the_findings_that_need_a_listing` shows that a pipeline with no catalog answers the same minus those findings, and the parity legs of the pipeline and the browser use the deferral, so no row of the table changed.

The listing does not cover a startup parameter file that the AVM reads at every start without a command naming it (`$DLC/startup.pf`, or the file that `PROSTARTUP` names) and that holds `-assemblies`. A project that does this must put `-assemblies` or a `-pf` word in `[build.workers].command`, `[run].parameters` or `[run].command`, or an `assemblies.xml` file in the root, to silence the finding.

The language server reads an `assemblies.xml` or a `-pf` file change through its watcher, as it reads an `oxabl.toml` change. A `-pf` file outside the workspace root is a configured input, so the server keeps its event.

**The fix.** The rule adds a deferred fix (`Deferred::AddUsing`) to the finding of a name with no `.`. The pipeline makes its edit or drops it, because the rule cannot list the classes of the workspace.

**The class listing.** The fix reads the `ClassListing`s under each include path entry that `completion.md` ("The class listing") describes, through a `ClassCatalog`. The walk does not cover an entry `$DLC` or `$DLC/...` of `[workspace.sources].include_paths`: that is the OpenEdge installation, where Progress ships compiled `.r` files with no source beside them, and its shipped classes (`Progress.*`, `OpenEdge.*`) are already in the built-in catalog and the shipped-namespace rules. The preprocessor and `RUN` still search these entries. An orphan `.r` file in a workspace include path still makes the listing incomplete. `oxabl_pipeline::fix::using_for` makes the edit from the listing, the built-in class catalog and the root's own text, and the `USING` edit is the one that type completion makes (`completion::types::Preamble`), so the two cannot disagree. The same listing says whether the finding stands. The deferred fix stays in the kept fixes of the document, and a code action request fills it from the session's listing. The daemon drops the listing on a created or deleted `.cls` file, as for completion, so the next request sees it. A request waits, up to 1.5 s in all (one deadline for the request, not one for each fix), only for an entry that has no list yet; a stale list is served as incomplete, so the fix is not offered until a new walk ends. The main loop never waits for a walk that changed class files started. A client with no catalog leaves a deferred fix as it is (`fix::Placer`).

The fix is offered only when all of these are true:

- the listing is complete (not past its file limit, each entry listed);
- exactly one class has the simple name (case-insensitive) across the listing and the built-in class catalog (`oxabl_semantic::builtin::Catalog::types`). A built-in class and a workspace class of one name, or two built-in classes in two packages, have no fix. A listed class counts once only when its header scan found its declared name;
- no `USING` of the file already names a class of that simple name;
- the `USING` edit can be placed (below), and the fix has the condition `WholeExpansion`. (The `USING` edit lies at the top of the file, where `Preamble` accepts no directive and no include, so no `&IF` branch holds it.)

**The `USING` edit** is the one of completion ("The `USING` edit"), made by the same function from the root's own text:

- after the last `USING` statement at the top of the file: a line break, then `USING pkg.Name.`, at the indentation of that statement;
- with no `USING`: at the start of the line of the first statement, after a header comment: `USING pkg.Name.` and a line break;
- no edit when an include reference or a preprocessor directive comes before the first statement, or the first statement or the last `USING` is not own text.

All findings of one class name in a file get the same fix, so `--fix` adds one `USING`.

### Class contracts (CL008 to CL010)

`Add OVERRIDE` is preferred. It inserts ` OVERRIDE` after the last access word of the method header, or after `METHOD`.

`Add a stub of <method, property or event> <name>` is not preferred. It inserts the member before the `END` of the class, at the indentation of the first member. `class-members.md`, "Class contracts", says when each fix is offered.
### Change to a near name

Title ``Change to `x` ``, not preferred: the name is a guess, so `--fix` never applies it. The edit writes the near name over the misspelled one. A finding has it only when its hint names exactly one candidate (`docs/design/finding-hints.md`).

## Out of scope

- Fixes that edit an include file, or more than one file (a shared
  `NO-UNDO` on the producer and every consumer).
- A fix for each finding of other rules. Each new fix is a new step that uses
  this model.
- `source.fixAll`, "fix all of this rule in the file", and fixes in the wasm
  client.
- Applying fixes again until no fix is left (`--fix` is one pass).

## The seams for source actions (#443)

Source actions (keyword case, abbreviations, organize `USING`, AppBuilder
markup) use these parts:

- `Edit` and the token guard. A source action is a list of edits with an
  expected token change, like a fix. Keyword recasing keeps each token kind,
  so its expected stream is the stream before it.
- The mapping rules of "From expanded text to the file", for an action that
  reads the analysis (organize `USING` reads the resolver).
- The keyword case function.
- The `USING` edit and the class listing.
- The apply engine of `--fix` (dedupe, overlap, all or none, re-read before
  write, encoding). `oxabl fix --keyword-case` can call it with the edits of
  an action in place of the preferred fixes.
- `codeAction` dispatch: #443 adds `source.*` kinds next to `quickfix`, and a
  `codeAction/resolve` for the costly actions.
