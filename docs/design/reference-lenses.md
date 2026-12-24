# Reference-count code lenses

A reference lens is a line of text above a declaration. It says how many
places use the declaration. `oxabl lsp` makes it from the same search that
find references runs (`docs/design/references.md`). The count and the answer
of find references for the same symbol are one answer.

These lenses are not the database effect lenses (`code_lens.rs`). The two
kinds have their own settings. A client can turn one on and the other off.
Both kinds come in one `textDocument/codeLens` answer.

## What gets a lens

| Declaration | Lens text |
| --- | --- |
| Procedure, function, method, property | `N references` |
| Class, interface | `N references`: the places that name the type |
| Program (a root file that is not a class and not an include) | `N references · used by M files`, on line 1 |

`N` is the length of the find references answer for the declaration, without
the declaration itself (`includeDeclaration: false`). `M` is the number of
files that have one of these places. A
constructor, a destructor, an event and a variable have no lens. A built-in type
or member has no declaration in the workspace, so it has no lens either: its
references are found from a use (`docs/design/references.md`, "Built-in names").

The ranges come from the outline of the open text. A declaration that an
include holds gets its lens in the include, not in the file that includes it.
An include is analysed in the selected include context, as for find
references.

## On a `.df` document

A configured schema file (a file that `[workspace.schema].files` names) has a lens above each `ADD TABLE`, `ADD FIELD`, `ADD INDEX` and `ADD SEQUENCE`. A `.df` file that no `oxabl.toml` names has none: it may not be the schema of the code. The setting is the same `referenceLenses` setting, and a client that asks for the lenses of an ABL file gets these for a `.df` file in the same way (`textDocument/codeLens`, then `codeLens/resolve`). At most 20,000 lenses are listed for a document (the first in file order); a client resolves only the lenses in view.

The counts are not made by a references search. They come from the usage index of the last workspace pass, one lookup for each lens (`oxabl_pipeline::schema_document::object_use`), so a lens is a hash lookup and a short walk over the rows of one table and not a search over the workspace. The count and the places of a field are the rows of `UsageIndex::field_usage` that name the field (`FieldUsage::named`), which the daemon test `df_lens_counts` cross-checks with the places of find references, with a whole-record statement in the workspace.

| Declaration | Title | The count is |
| --- | --- | --- |
| A table | `used in 14 units, 3 writing` | The units that use the table, as `oxabl/tableUsage` lists them; the units that write it |
| A field | `14 references, 3 writers` | The places that name the field, as find references lists them; the units that write it, a statement that covers the field as part of a record (`BUFFER-COPY` to a temp-table, say) included. A statement that covers the field as a record (`BUFFER-COPY`, `EXPORT`) names no field and is not counted |
| An index | `used by 22 searches` | The searches that chose the index, named by `USE-INDEX` or not (`UsageIndex::index_choice`) |
| A sequence | `5 references` | The places of the references search of the sequence (`oxabl_daemon::references::sequences_uses`) |

The usage index has no rows for a sequence, so the places of the sequences are counted by a references search. The lens thread does not run it. The thread that waits for the index of a pass (below) counts the places of every sequence of the schema in one search once the titles of the index are shown, and keeps the counts with the id of the pass. A sequence lens reads them as the other lenses read the index: until the counts of the pass exist its title is `usage not known yet`, and the client is asked for the lenses again when they do. A search that does not end (60 s, or the connection closes) leaves the lenses of that pass at `usage not known yet`; the next pass searches again. A call of `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` with a computed name marks the count `5+`, as a gap does for a table. Because the lens and the references list are one search, their counts are equal (`df_references_lsp::a_sequence_lens_counts_its_places_and_a_computed_name_makes_it_a_lower_bound`), and a held search leaves every other lens alone (`a_sequence_lens_never_waits_for_a_search_and_the_client_is_asked_again_when_it_ends`).

A table is counted in units and not in places: the usage rows keep a statement for each use of a table and the name of a table that a field qualifier writes has no row of its own, so a count of places is not in the index. The title says units, so that the number is not read as the length of find references. For a field the rows are the places that find references gives from the `.df`, and the number of places is the count. A statement that covers the field as a record is no place of either (`crates/oxabl_daemon/tests/integration/usage.rs` and `df_lens_counts.rs` compare them).

With two or more databases each count is that of the object in the database of the document. A file that several databases load counts each on its own, as `dba: used in 1 unit; dbb: used in 2 units`: a unit that uses both copies is one unit of each. The hover of a name in such a file has one usage line for each database.

**The marking rule.** A count that a gap can reach is written with a `+` (`14+ references, 3+ writers`), with the word `incomplete`, the first reason and the number of the others, as for ABL (`used in 4+ units, 1+ writing · incomplete: a field is named at run time`). For a table and a field every gap of the pass marks the count: a dynamic query or buffer, a field named at run time, a skipped statement, an include that did not expand, a recovered parse, a file past the analysis limit, a name that the analysis could not place, text no file wrote, a file with more uses than the index keeps, and a file that the pass could not analyse. A name that cannot be a table of the schema (`FIND widget`, a table of another database) is no gap and marks nothing. For an index, only what can hold a search marks it: a search whose index oxabl cannot name, and the gaps of `GapKind::can_hold_search`. A field named at run time can name a field and cannot choose an index, so it marks the counts of tables and fields and not those of indexes.

**The click** runs `oxabl.showReferences` with the places of the count: the names of a field, the statements of a table, the searches of an index. The list is cut at 1,000 places; the number in the title is not. The text of each place is read as the session reads it (open buffers over the disk).

**No wait on the loop, and none on the request.** The loop only queues a resolve to the lens thread of the client (`df_lens.rs`). The thread reads the index of the last pass only when that index is built (`oxabl_daemon::usage::latest_built`), and builds nothing. With no built index (no pass has run with usage rows, or the pass is new and its index not built) the title is `usage not known yet` and it opens nothing. After each resolve a second thread, one at a time, waits for a current pass and builds its index (`oxabl_daemon::usage::wait_for_index`, which asks the session to keep usage). When the pass it ends with is not the pass that the last titles read, the client is asked for the lenses again (`workspace/codeLens/refresh`), so a count that an edit and a save changed is shown again after the next pass, and a client that already has the titles of the current pass is not asked. A client with no refresh support shows the old title until it asks again. A resolve for a text that changed since the lens was made is `ContentModified`. The existing refresh after a save or a change on disk (below) reaches these lenses too.

## Lazy resolve

`textDocument/codeLens` gives ranges only. A lens has no command and no count.
Its `data` holds the file, the version of the text, the byte of the name and
the kind. The client asks for the count with `codeLens/resolve` when the lens
comes into view. This is the only place where the search runs, so a file that
nobody looks at runs no search.

## One search for the lenses of a file

The first resolve of a file starts a batch. The batch counts every lens of the
file with one search (`oxabl_daemon::references::answer_batch`). It analyses
the unit once, gets the workspace pass once, and analyses each other file that
one of the declarations can be named in once. In each such file it collects
the places of every declaration. The answer of each lens is the same as the
answer of a search for that lens alone: its count, its list and its reasons.
The lenses of a class are about the same declarations and the same other
files, so one search costs about as much as the search of one lens.

A resolve that comes while the batch of its file runs joins the batch. It
waits as data, with no thread of its own, and gets its answer when the batch
has counted its lens. The search counts all lenses at the same time. After the
search, the batch gives the answers of the lenses that a resolve waits for
first, and does the override check (see below) for them first. The batch keeps
every title that it can keep (see "Cost"), so a later resolve of another lens
of the file is a lookup. A title that the batch cannot keep (its answer can
change with no edit, as when the workspace pass is not ready) is given only to
the resolves that wait for it: a resolve that comes after the answer starts a
new search, even in the short time before the batch closes. A batch is for one
version of the text, one unit and one state of the session: a resolve after an
edit, a change of the configuration or schema, or a change on disk starts a new
batch. The lenses of
a batch come from the outline cache of the server, which
`textDocument/codeLens` filled for the same version of the text, so a new
batch does not parse the text again. The server makes the list of lenses
before it takes the lock of the batches.

Each batch has its own runner (a thread), up to 16 for each client, so a
short batch does not wait for the end of a long one. The other files are
analysed on the pool of threads that every search of the daemon shares
(`docs/design/references.md`), so their analyses in progress do not grow with
the number of batches. The analysis of the unit that asks, its dependency
graph and the override check run on the runner, so up to 16 of each run at one
time for a client. A batch over the limit waits in a queue for a runner. The
member lenses also ask whether the member overrides or implements another (see
below). The batch asks this for all its members with one more analysis of the
unit.

A runner or the checker of kept titles (below) can end with a panic that no
guard of a search catches. Then the resolves that it had get an
`InternalError`, and a new thread takes the batches or titles that wait, so
no resolve waits for a thread that is gone.

A resolve with a kept title that read a workspace pass (see "Cost") does not
join a batch. One thread for each client checks whether the pass of the kept
titles is still the current one, for every such resolve that waits, and ends
when none is left. When the pass is current, the resolve gets the kept title.
Otherwise it joins the batch of its file.

`$/cancelRequest` stops a resolve, and the server answers `RequestCancelled`
at once: also when the resolve waits for the check of a kept title, or waits
in a batch that waits for a runner. When every resolve of a batch is
cancelled, the batch stops:

- A batch that waits for a runner goes from the queue.
- A batch that runs stops before its search, while it waits for the workspace
  pass, and between two other files.
- A batch does not stop while it analyses the unit that asks, while it
  analyses one other file, or while it does the override check. These end and
  their answers are dropped.

A resolve for text that has changed since the lens was made answers
`ContentModified`. The offsets in the data are for the old text. The client
asks for the lenses again.

## An incomplete count says so

A count is exact only when the answer has no gap of the referent (the gaps of
`docs/design/references.md`). When it has one, the title shows `N+`, the word
`incomplete` and the first reason, cut to 60 characters. A second reason adds
`(+K more)`:

```text
12+ references · incomplete: other files are not searched: no include path…
```

A program lens with gaps shows `used by M+ files`.

A standing gap is the same for every request of the workspace (a file that
oxabl cannot analyse, an incomplete dependency set). It does not mark a count,
because a workspace nearly always has one and a mark on every lens would hide
the marks that matter. Find references and the lenses write it to the log once
per session.

A few calls are the exception. Some calls have a target that no search can
follow. A bare number would let a user delete a procedure, a program or a class
that such a call still reaches. So a count is marked when a call of the
workspace can reach that kind of declaration.

A call can reach an internal procedure or a function with no static trace in the caller: a `RUN` through a handle, a super procedure (`SESSION:ADD-SUPER-PROCEDURE`, then a plain `RUN name`), `PUBLISH` and `SUBSCRIBE`, a persistent trigger, a callback, a CALL object, `RUN VALUE`, `DYNAMIC-FUNCTION`. So a routine lens is marked when a call of the workspace can reach its name, and has an exact count otherwise. `Referent::search` builds one list of reasons for the lens and for a rename of the routine (`docs/design/rename.md`). A rename refuses on the same reasons, except a call with a computed name, which it only warns of.

A declaration is marked only when the calls index shows a call that
can reach it. Each workspace pass reads the calls of every file
(`FileCalls::dynamic`, `DynamicCalls` in `crates/oxabl_index/src/calls.rs`)
and keeps which of these exist:

| Declaration | Marked when the workspace has | Text |
| --- | --- | --- |
| Procedure, function | A call of its name through a handle that is not followed (`RUN p IN hParameter`, `ON ... PERSISTENT RUN p IN h`), a `RUN SUPER` outside a class (every routine), or a `RUN` of its name that no statement reads (an `EDITING:` block) | `a call through a handle can call it` |
| Procedure, function | `ADD-SUPER-PROCEDURE`, and a `RUN` of its name that names no program or, through a handle, another program | `a super procedure can supply it` |
| Procedure, function | A string that is its name, with or without a suffix such as `:U`: a callback, `PUBLISH`, `SUBSCRIBE`, `RUN-PROCEDURE`, a `DYNAMIC-FUNCTION` with a literal name, or any other string | `a string that is its name can run it` |
| Procedure, function | A `SUBSCRIBE`, `RUN-PROCEDURE`, `EVENT-PROCEDURE` or callback whose name is computed | `a computed event or callback name can run it` |
| Function | A `DYNAMIC-FUNCTION` whose name is not one string. A procedure is not marked | `a DYNAMIC-FUNCTION can call it` |
| Procedure, function | A `RUN VALUE`, an `ON ... PERSISTENT RUN VALUE(...)` or a `CREATE CALL` | `a RUN VALUE can run it` |
| Procedure, function | A `RUN` of r-code with the stem of the routine's program | `a RUN of r-code can run it` |
| Program | A `RUN VALUE`, an `ON ... PERSISTENT RUN VALUE(...)` or a `CREATE CALL` | `a RUN VALUE can run it` |
| Program | A `RUN` of r-code with the stem of the program's file (`RUN dir/x.r` marks `x.p` and `x.w`, also `RUN x.r PERSISTENT SET h`) | `a RUN of r-code can run it` |
| Class, interface | A `DYNAMIC-NEW` | `a DYNAMIC-NEW can create it` |
| Class, interface | A `DYNAMIC-INVOKE` or a `CREATE CALL` (a static method by class name) | `a DYNAMIC-INVOKE can name it` |
| Class, interface | A `DYNAMIC-PROPERTY` | `a DYNAMIC-PROPERTY can name it` |
| Method, property | A `DYNAMIC-INVOKE` or a `CREATE CALL` | `a DYNAMIC-INVOKE can call it` |
| Method, property | A `DYNAMIC-PROPERTY` | `a DYNAMIC-PROPERTY can name it` |
| Class, interface | A `Progress.Lang.Class` call that gives a class by a name (`GetClass`, `GetConstructor`, `GetConstructors`) or reaches a member by a name | `a class reflection call can reach it` |
| Method, property | A reflection call that reaches a member by a name or lists the members (`GetMethod`, `GetMethods`, `GetProperty`, `GetProperties`, `GetEvent`, `GetEvents`, `GetVariable`, `GetVariables`, `Invoke`, `GetPropertyValue`, `SetPropertyValue`). `GetClass` alone reaches no member | `a class reflection call can reach it` |
| Method, property | A `Subscribe` or `Unsubscribe` of a class event with the method name as a string (`Subscribe(THIS-OBJECT, "OnChanged")`): marks the method of that name, or every member when the name is computed. A call with three or more arguments is a method of another class: a class event's `Subscribe` takes one or two | `a class event Subscribe can call it` |
| Method | It overrides a method (`OVERRIDE`, also of a `Progress.Lang.Object` method such as `ToString`) or implements an interface method, or oxabl cannot tell (a supertype that it cannot resolve or read, an overload it cannot match) | `calls through a supertype are not counted` |
| Property | Its class names a parent or an interface | `calls through a supertype are not counted` |
| Every declaration | A file that oxabl cannot analyse, or that has an include that does not resolve or cannot be read, a parse error, or text that the preprocessor drops without the facts to decide (an `&IF` on `PROVERSION` with no `proversion` set) | `a file oxabl cannot read can reach it` |

A static `ON ... PERSISTENT RUN x.p` of a trigger is a use of the program, so it is in the count. Only the stem is compared for r-code: the runtime finds the r-code on the PROPATH, which the search does not read, so the lens of any program with that stem is marked and never shows an exact count.

```text
2+ references · incomplete: a call through a handle can call it (+1 more)
1+ references · used by 1+ files · incomplete: a RUN VALUE can run it
```

The search of a member reads the files that name its class or a subclass. It
does not read the files that name only a supertype, and a call through the
supertype (a base-class variable, an interface variable, the template method of
a base class, `STRING(obj)`) reaches an override or an implementation. So the
server asks the same question as go to super method
(`oxabl_daemon::hierarchy::may_override`, from `oxabl_index::hierarchy`) for
each member and marks the count when it finds a super-member or cannot tell.
A better count would add the places of the super-member to the search.

A workspace with none of these shows exact counts for programs, routines,
classes and members that override nothing. A `DYNAMIC-NEW` alone does not mark a member: an object that it makes
is used through a typed variable, and that use is a reference. A file that
oxabl cannot read can hold any of these calls, so one such file marks every
count that a dynamic call decides.

Find references does not show these marks. It lists the places and claims no
number. Its standing gap for a `RUN ... IN` a handle is as before. The search
gives the marks in `Search::counts` (`oxabl_pipeline`), the daemon in
`ReferenceAnswer::count_reasons`, and only the title of a lens reads them.

The search reads only the files of the workspace. A caller from outside is
never visible: an AppServer client and a program that starts with `-p`. So a
count of `0` or `1` says only that the workspace has no other use that the
lens follows. Treat it as a hint for a delete, not as a proof. `PUBLISH` and
`SUBSCRIBE` are calls in the workspace that the lens does not follow: they are
the reason that every routine is marked.

A method overload has the count of all overloads of its name, as find
references has. Two overloads of one name show the same number.

When no count is known, the lens says so and opens nothing:

| Case | Title |
| --- | --- |
| The declaration is not analysed (for example, it is in an `&IF` branch that the preprocessor drops) | `references not known: oxabl does not resolve this name` |
| The file gives no analysis | `references not known: the file gives no answer: <reason>` |
| The analysis panics | `references not known: the analysis failed: <message>` |

A number is never shown for these. A request that a client cancels, or that an
edit replaces, is an error, not a title.

## The command

A resolved lens runs the client command `oxabl.showReferences` with three
arguments: the file URI, the position of the name (the anchor of the list) and
the list of places, as LSP `Location` values. The list is the one the count
counts, so the list and the number are one answer, a program lens has a list
too, and a click runs no second search. The VS Code extension registers the
command and shows the list with `editor.action.showReferences`. A client
without this command shows the title and does nothing on a click. The answer
to a resolve grows with the count, because it holds every place.

## Settings

The setting is a client setting. It is off until the user turns it on.

| Client | Setting |
| --- | --- |
| Initialization options and `workspace/didChangeConfiguration` | `referenceLenses`: a boolean, or an object with a boolean `enable` (`settings.oxabl.referenceLenses` in the notification) |
| VS Code | `oxabl.referenceLenses.enable` (default `false`), applied at once |

The effect lenses follow `oxabl.toml` (an effect rule, or the transaction rule
TX004), and not this setting. VS Code's `editor.codeLens` turns off both.

The client must advertise `textDocument.codeLens`. With dynamic registration
the server registers `textDocument/codeLens` for each open file that can have
a lens of either kind, with `resolveProvider` on when the setting is on. A
change of the setting registers again. With static capabilities the server
advertises `codeLensProvider` at the handshake when the setting is on or an
effect rule is on; `resolveProvider` is on when the setting is on. A static
client must restart to use a changed setting for the capability. A static
client that got `resolveProvider: false` gets no reference lens when the
setting is turned on later, because it would never resolve one. Turning the
setting off still applies to the answers, and the server asks for a refresh
with `workspace/codeLens/refresh`.

## Cost

The first resolve of a file costs one search (see "One search for the lenses
of a file"), however many lenses the file has. The lens needs no work until
one lens of the file is seen.

The server keeps the title of each lens that a batch counted. A second resolve
of the same lens (the same file, unit, declaration and text version) runs no
new search while the session is unchanged: the generations of the buffers, the
configuration and the schema are the same, and no watched file changed on disk.
A kept title also holds the workspace pass that its search read. On a resolve
the server checks, as find references does, that this pass is still the current
one (on the thread that checks kept titles, see "One search for the lenses of a
file"): the pass is built again when a file of the workspace changes, also with
no watcher event (a client with no watcher, an include path outside the
folder). So a count is never older than the answer of find references for the
same symbol. A change on disk that is reported while a search runs empties the
cache and moves a counter that the search checked before it keeps its title, so
the answer of that search is not kept.

An answer that a later request can change with no edit is not kept: a
workspace pass that was not ready or that failed, or a title with no count.
The cache holds only the titles of the current session generations and of the
current version of each file; a new version of a file drops the old ones.
Each title holds every place of its answer, so the cache also stops at 100,000
places in all (a title with more places is not kept) and at 4,096 titles.

An edit changes the version of the text. VS Code asks for the lenses again
after each edit, and then the lenses that are in view start a new batch: one
search for the file again. This per-edit cost is the reason the setting is
off by default.

### What one other file costs, and why the pass keeps no table of places

A batch analyses each other file again: it expands, parses and resolves it, works out what each navigation site names and reads the calls of the file. One analysis of a file gives all of that once: the parse serves the semantic model, the calls and the outline of the routines, and the keys of one symbol are worked out once for all the sites that name it (`crates/oxabl_pipeline/tests/integration/navigation_cost.rs` counts both).

On the workspace of `gen-workspace --preset erp`, with 24 threads, the eight lenses of a class that 905 files name take about 1 s on a warm daemon and about 10 s of CPU, about 11 ms for each file. With eight lenses most of that is the analysis of the files; what a file costs for each further lens is small beside it. The workspace pass takes about 4 ms of CPU for each file.

A batch could analyse no other file if the pass kept, for each file, a table of its sites. Three facts rule that out:

- The table must answer every referent, so it must hold the keys of every site and not only of the sites that spell one name. To work the keys out is about a third of the instructions of a searched file, so the pass would take about twice as long, whoever asks for lenses later.
- A searched file of the `medium` preset has about 13,000 sites. At 8 bytes for a site this is about 100 KB for a file and about 1 GB for the `erp` workspace, whose daemon holds about 650 MiB when it is idle. This is an estimate, not a measurement.
- The table would be a second implementation of the search. The unresolved names, the calls through handles, the fields that several databases leave open and the text that oxabl does not model are all judged for one name. The answers of the two paths would have to be held equal by tests, where today there is one path.

A table that the search keeps for the files it has analysed has the last two costs too, and it does not help the first batch of a class.

The units of one search share the outlines of the files that they name (`SearchOutlines`). An outline is kept by the path and by the text that it was made of: a unit that reads another text (an open buffer, an edit during the search, another expansion of the file) makes its own. Only the outlines are shared. Each unit still reads and expands a declaring file itself and places the declarations with its own source map. The outlines go away with the search, and one search keeps outlines of at most 32 MiB of text.

A unit that many names are searched in scans its text for the first of them only. Then it builds a table of its words, once: one for the places of a name, which the search of a name that is always written whole asks (after 12 names), and one for the statements that the parser skips (after 4 names). Building a table costs about as much as those scans, so a search of few names builds none. A name that is not one word (a program path) always scans. The tables answer as the scans do (`references/words.rs` compares them over many short texts).

For a name that is always written whole, the sites to read are those that hold a place of the name: only the sites that start close enough to a place are looked at, each once. The keys of the symbols that a skipped statement touches are gathered once for a unit.

The override check of a batch reads every member in one snapshot, so an open class file is indexed once for it and not once for each member (a file on disk has its facts kept already). A write cancels the snapshot as before: the member being read fails, and the rest take a new one.

The server turns the places of each title into lines and columns from where the lines of each file start. It builds no rope of a file for them, and the titles of a batch find the line starts of a text once.

## The client asks again

A client asks again for the lenses of a file only when that file changes. A
count and its list come from the other files too. So the server sends
`workspace/codeLens/refresh` (when the client supports it and the setting is
on) after a `didSave`, after `workspace/didChangeWatchedFiles`, and after an
edit of a file when the lenses of another file were asked for. The request is
debounced: it comes five debounce windows (1 s) after the last such change,
and a burst of changes sends one. An edit of the only file that has lenses
sends none, as the client asks for that file by itself. A client that does not
support the refresh shows an old count and list until the file changes.

## Tests

`crates/oxabl/tests/lsp_tests/reference_lens_lsp.rs` runs the real `oxabl lsp` over
stdio. It checks that every count equals the length of find references for
the same symbol, and that the lens leaves out the declaration. It also checks
the counts of a program, procedures, a class, an interface, a property and
methods; that a listed lens has no count; the command and its arguments; the
count with no include path and with a file that has a parse error; a lens for
text that changed; a declaration that oxabl does not resolve; the setting
(off by default, on from the options, off and on again at run time, and the
registration for a client that registers; a static client that was not told
that lenses resolve); the list that each lens opens (equal to find references
for a symbol, the places that run a program for a program); a procedure that a
handle can call (never a bare number); the standing gap in the log, once; the
cache (a second resolve runs no search; a change in another open file, a
change of a file on disk with and with no watcher event, and a change that
comes while a search runs, run a new one; an answer that a later request can
change is not kept); the counts for each kind of call that a search cannot
follow (for routines, each row of the table above with a routine that it
reaches and one that it cannot, and a rename of both that agrees with the lens (a computed name marks the lens and lets the rename through); `RUN VALUE`, a computed persistent trigger and `CREATE CALL` for
programs; an override, an implementation and a property of a derived class;
text that the preprocessor cannot decide; the dynamic and
reflection calls for classes and members; a file that oxabl cannot read), and
the exact counts of a workspace that has none; the refresh request after a
save, a disk change and an edit of another file, and one request for a burst;
the effect lenses with the reference lenses beside them; and the batch: the
lenses of a file that are resolved at once have the counts and lists that each
lens has alone, one search analyses each other file once for all the lenses of
the file, a batch whose resolves are all cancelled answers each of them
`RequestCancelled` and stops before it analyses every other file, a kept title
and the batch of another file do not wait for two long batches, and a panic
for one lens in a file costs only that lens; the runners: no more than 16
batches of a client run at one time, a batch waits while the most runners run,
a cancel answers a resolve whose batch waits for a runner or whose kept title
is checked before the batch or check ends, and a runner or checker that panics
answers its resolves with an error and leaves its place to a new thread; and
the threads: resolves that
wait and searches that run together start no thread for each resolve and no
new thread to analyse a file, and the threads of the searches end soon after
them. In test builds only, a file with
`OXABL-TEST-HOLD:daemon.reference-unit@<ms>` makes its analysis in a search
wait, a file with `OXABL-TEST-PANIC:daemon.reference-part:<name>` panics when
a search collects the places of the referent `<name>` in it, and a source with
`OXABL-TEST-COUNT:lsp.reference-lens` makes the server write the files that
the search of each batch analysed to the log (`window/logMessage`). A
workspace root whose path holds
`OXABL-TEST-BOUND:lsp.reference-lens-runners@<n>` gives each client `n`
runners, a source with `OXABL-TEST-PANIC:lsp.reference-lens-thread` makes the
runner of its batch panic outside the guard of the search, and a source with
`OXABL-TEST-HOLD:lsp.reference-lens-check@<ms>` or
`OXABL-TEST-PANIC:lsp.reference-lens-check` makes the check of its kept title
wait before it reads the workspace pass, or panic after it. The cache
bounds are tested in `crates/oxabl_lsp/src/reference_lens.rs`, because no
client can see the size of the cache. The `reference-lenses` scenario of
`clients/vscode/test/e2e` shows the lenses in a real VS Code, clicks the
procedure lens and the program lens, and counts the rows of the references
view against the number on the lens.

The lenses of a `.df` document are tested by `crates/oxabl/tests/lsp_tests/df_references_lsp.rs`: the title of each kind (and of a delta), the click, a configured and an unconfigured file, the setting, a gap that marks the counts and a name that is no table that does not, the count after a change on disk and the refresh, a resolve with the index held (`OXABL-TEST-HOLD:daemon.usage-index@<ms>` in `oxabl-relations.toml`: it answers at once with `usage not known yet`, and the client is asked again when the build ends), and a resolve for changed text. `crates/oxabl_daemon/tests/integration/df_references.rs` and `usage.rs` check that the count and the places of a field are the places of its references search, that the count of a table is the units of `oxabl/tableUsage`, and the gaps.

`crates/oxabl_pipeline/benches/references_bench.rs` measures the two parts of
a batch that grow with the workspace and with the lenses of a file, on a
synthetic workspace in memory (a class with 70 methods and 2,000 programs that
name it): `references/search_every_lens_of_a_class` finds the files of each
lens (`Referent::search`), and `references/sites_of_a_unit_for_every_lens`
collects the places of each lens in one program with one `ReferenceMemo`
(`Navigation::references_with`). `crates/oxabl_pipeline/tests/integration/navigation_cost.rs` counts the work of one searched unit: one parse of its expanded text, and no more work for the keys of a symbol when the unit names it more often.
