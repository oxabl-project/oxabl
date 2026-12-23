# Find references and the call hierarchy

`oxabl lsp` answers `textDocument/references` and the three call hierarchy
requests: `textDocument/prepareCallHierarchy`, `callHierarchy/incomingCalls`
and `callHierarchy/outgoingCalls`. Each answer is in the bytes of physical
files: a name written in an include is placed in the include, as for go to
definition (`docs/design/navigation.md`).

## One resolution

Go to definition finds what the name at the cursor refers to. References use
the same resolution (`oxabl_pipeline::Navigation`): a reference is a name
whose definition is the same declaration, the same program file, or the same
undeclared procedure of a program (`RUN p IN h` where the program that `h`
runs does not declare `p`). There is no second resolver. A name that go to
definition does not resolve has no references.

Two names have one identity even when their declaration has no place in an
outline:

- An internal procedure that a program declares in one of its includes is
  found in the expanded program, so `RUN p IN h` and the `RUN p` of the
  program name one declaration, in the include.
- A class member written in an include of its class is found in the expanded
  class, so a call from another file, a call in the class and the declaration
  name one member, in the include. Only when the class cannot be expanded is
  it the member of that name of that class, with no place: the answer then
  says that its declaration and its uses in the class can be missed. An enum
  member is a member like any other.

Each occurrence of a database table or field also says two things about the
use. `write` is true when the statement changes what the name stands for (an
assignment target, a record that it creates, changes or deletes). `abbreviated`
is true when the last `.` segment of the written text is a proper prefix of
the name, ASCII case ignored: ABL accepts `customer.CustNa` for `CustName`
when the prefix is unique. Both are false for every other referent and for a
declaration. A name written in full is never abbreviated.

The code is in `oxabl_pipeline::references` (one compilation unit) and
`oxabl_daemon::references` (the search over the workspace).

## Where the search goes

| The name refers to | Files searched |
| --- | --- |
| A local name: a variable, parameter, buffer or temp-table of the unit, a variable of a routine or method | The compilation unit only |
| A name declared in an include, outside a routine | Each unit that expands the include. For a procedure or function, also each file with a `RUN` edge to such a unit; for a member written in a class, also where the members of that class are searched |
| A database table or one of its fields | Each file with a schema edge to the table |
| A field of a temp-table that copies a table with `LIKE` (`tt.field`, or the bare `field` that a record scope ties to the temp-table) | The unit, or each includer when an include declares the temp-table. It is the temp-table's own field: the references of the database field do not list it, and its references do not list the database field. Go to definition still goes to the field in the `.df` |
| A program (`RUN x.p`, `ON ... PERSISTENT RUN x.p`) | The program, and each file with a `RUN` edge to it |
| An internal procedure or user-defined function of a program | The program, and each file with a `RUN` edge to it: such a file can set a handle with `RUN ... PERSISTENT SET` |
| A class | The class file, and each file that names the class |
| A member of a class (method, property, event, data member, enum member) | The class file, each file that names the class, and each file that names a class in this set, again and again: a class that names the class can inherit the member |
| A built-in type or member (`Progress.Lang.AppError`, `GetMessage` of an error) | Each file whose analysis used the id (see "Built-in names") |

The edges come from the workspace dependency graph (`ReverseGraph`), the graph
of `oxabl/impact`. A search reads the edges by file id and turns the files it
lists into paths at the end (`docs/design/workspace-pass.md`). The unit that asks is analysed first, on its own snapshot.
Then, only when other files can name the referent, the request waits for a
current workspace pass, and analyses each other file on a worker thread with a
fresh snapshot, with the open buffers over the disk. No snapshot is held while
the request waits, so the request never stops an edit. One request analyses at
most 2000 other files (`oxabl_daemon::references::MAX_UNITS`). The files that
declare the referent come first, so the limit never cuts them.

The other files of every search are analysed on one pool of threads, as many
as `available_parallelism`, that the whole daemon shares
(`oxabl_daemon::references`). The searches take turns, one file at a time, so
the number of analyses in progress does not grow with the number of requests,
and a short search does not wait for the end of a long one. A request that
waits for its search holds no analysis thread, and a request that waits for a
workspace pass holds no place in the pool. A thread of the pool that has had
no work for 5 seconds ends. The allocator keeps the memory that a thread freed
until the thread ends, so this gives the memory of a large search back soon
after it. A `$/cancelRequest` stops a request while it waits for the pass (the
pass goes on and is kept for later requests), and between two files. The
request answers `RequestCancelled`.

The search starts from a current workspace pass. It reuses a walk for added
files for at most one second (a poll of `oxabl/freshness` reuses one for two),
so a file written more than a second ago is found or the pass is run again.
A file that the client reports as created or deleted with
`workspace/didChangeWatchedFiles` is in every search that starts after the
report, also within that second. So expanding many call hierarchy nodes does
not walk the workspace each time. One forced pass runs at a time for a workspace root: a request that finds the index
out of date while another rebuilds it waits for that pass and checks again, so
several requests after one change share one pass, also when they are
cancelled.

A pass after an edit analyses only the files that changed and the files that
read them, and an open of a file with its disk text runs no pass
(`docs/design/workspace-pass.md`).

`includeDeclaration` adds the declarations of the referent. A program has no
declaration. A built-in type or member has none in the workspace, so
`includeDeclaration` adds nothing for it.

A static `PERSISTENT RUN` target of an `ON` trigger is a `RUN` of the program: it is a reference, an edge of the dependency graph and an outgoing call of the routine that holds the trigger, with its `IN handle` read as the `IN` of a `RUN`. The trigger of a `CREATE` widget `TRIGGERS` phrase is not read.

A `RUN` of r-code (`RUN dir/x.r`) is no reference. The runtime runs the compiled program, and the search does not know which source made it, so the target stays unresolved and the dependency graph has no edge for it. The workspace pass keeps the stem of each such target (`DynamicCalls::rcode_runs`). A count marks it (`docs/design/reference-lenses.md`), and a rename of a routine refuses on it (`docs/design/rename.md`).

A name that a `{&name}` substitution writes (`&SCOPED-DEFINE DOIT RUN x.p`,
then `{&DOIT}.`) has no bytes of its own in a file. It is placed at the
`{&name}` reference in the root that brought it in, for references and for
calls.

## Built-in names

The referent of a built-in type or member is the id of its row in the catalog
(`docs/design/builtin-data-layout.md`, "References"). Go to definition has no
location for it, but its uses in the workspace are known: in one unit, a use
is a navigation site whose symbol has the id in the side map of the symbol
table (`oxabl_pipeline::references::builtin`). A type is a use where a file
names it as a type, in a `USING` that names it, as a bare name under a
wildcard `USING`, in `NEW`, and in the header of a class that inherits it.

A member is searched with its **family**: the rows of the same name and kind
that its declaring type, the supertypes of that type and its subtypes declare.
So the references of `GetMessage` at `e:GetMessage(1)`, where `e` is a `CATCH`
variable of `Progress.Lang.Error`, list the uses through a variable of
`Progress.Lang.ProError`, through a user subclass of `Progress.Lang.AppError`
and through `THIS-OBJECT` in that subclass. They do not list a method
`GetMessage` that a workspace class declares: that method is its own referent.
The family does not split an overload set: a call refers to each overload of
the name, as for a workspace method.

Other files are not found through the dependency graph. The workspace pass keeps
the built-in uses of each file (`Semantic::builtin_uses`: the types and the
member rows, sorted) with the other parts of the file
(`docs/design/workspace-pass.md`). The first search for a built-in name after a
pass sorts the pairs (id, file) of the pass into one array, and a search reads
the files of the ids of its family. The search analyses only those files. It
reads no file under `[workspace.sources].dlc` or `OXABL_DLC_SOURCES`, nor under
a `$DLC` include path: they are the sources of the installation, and no
location in them is shown.

The gaps of the answer are those of any search: a unit with a parse error, a
statement that oxabl does not model, a file of the workspace that could not be
analysed (it has no recorded uses), the limit of 2000 files, and a call of a
method of that name through an object whose class oxabl does not know. A name
that resolves to a built-in or workspace member of another family is not a gap.
Rename refuses a built-in name (`docs/design/rename.md`).

Limits:

- A call that resolves to a method that a workspace class declares, such as an
  override of `GetMessage`, is a use of that method and not of the built-in
  one.
- A file with no built-in use of the id is not read, so a use through a variable
  whose type oxabl does not know is not found, and is not a gap of that file.

## From a `.df` document

`textDocument/references` on a name in a `.df` document answers with the uses of the table, field or index in code and the names in the configured `.df` files (`docs/design/df-documents.md`). The object is the name at the cursor (`oxabl_pipeline::schema_document::object_at`); the query is `ReferenceQuery::Schema` of `oxabl_daemon::references`. No unit asks, so no unit is analysed first: the search starts from the object.

| Object | Places in code | Places in the `.df` files |
| --- | --- | --- |
| A table | Every name that resolves to the declaration of the table (go to definition's key), in each file with a schema edge to the table | The `ADD`, `UPDATE`, `DROP` and `RENAME` of the table (declarations), and each `OF` and `ON` that names it |
| A field | The same, for the field: a qualified or bare name, an abbreviation, a use in an include | The directives of the field (declarations), and each `INDEX-FIELD` that names it |
| An index | The name that a `USE-INDEX` gives it | The directives of the index (declarations) |
| A sequence | Every name that resolves to the declaration of the sequence: a name of `NEXT-VALUE` and `CURRENT-VALUE`, and the string of a `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE` that is one literal, in each file with a schema edge to the sequence | The directives of the sequence (declarations) |

The code places come from the references search of this document, with the declaration of the table or field as the key, so a use found from a `.df` is the use found from the code. The search runs over the files with a schema edge to the table, as the search from a use does (the table above). An abbreviated name (`customer.CustNa` for `CustName`) is one place, the written name: the qualifier is not part of it.

An index has no key that a use in code resolves to. Its places are the `USE-INDEX` names of the searches that the last workspace pass says chose it with `USE-INDEX` (`oxabl_pipeline::usage`, `AccessUsage::reason`). The name is read in the text from the place of the search to the end of its phrase (`schema_document::use_index_name`): a comma, a period or a colon that ends a statement or a block header, or a bracket that closes, outside brackets, ends the phrase, so a `USE-INDEX` of the next phrase of a `FOR` or of a `CAN-FIND` is never the name. The phrase is read for at most 8,192 bytes. A search that names the index and that this does not place is a gap.

For a table or a field the answer also reads the gaps of the usage rows of the last workspace pass (a dynamic query, a field named at run time). When those rows are not available (no pass kept them yet, no schema is loaded), the answer has a gap that says so and is `volatile`: "not used" is never said while a dynamic use can be there, and a caller keeps no such answer.

With two or more databases the object is that of the document's database, so a use of `dbb.acct` is no place of `dba.acct`, and the `.df` files of another database are not listed. A document that several databases load asks for the object of each. An ambiguous use, and a use whose table is not certain, is a place marked as not certain (`docs/design/multi-database.md`, "References").

`includeDeclaration` adds the declarations of the `.df` files (the first column of the last table); the other names of those files are references and are always listed. The text of the open `.df` document is the text that the editor holds, so its places match what the editor shows. The other configured files are read from disk.

A sequence has no usage rows. Its places are the sites of the units that depend on it (`Reach::Sequence`): the files that read it by name and the files that call `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE`. A call of those whose operand is not one string literal has a computed name and can read any sequence: it is a gap of the unit (`computed_sequence_call`), reported once with the number of units. A call with a literal name is a use and no gap. The lens of a sequence counts these places (`docs/design/reference-lenses.md`).

**The gaps** are those of the search in code (a file that cannot be analysed, references that did not resolve, a statement that oxabl does not model) and, for a table and a field, the gaps of the usage rows of the last workspace pass: a dynamic query or buffer, a field named at run time, a skipped statement, an include that did not expand, a recovered parse, a name from text that no file wrote. Each can name any table and any field, and the dependency graph does not see them. They are the same for every request of the workspace, so they are standing gaps: logged once for a session. For an index, a search whose index oxabl cannot name, a gap that can hold a search (`GapKind::can_hold_search`), a cut list of searches and a `USE-INDEX` that cannot be placed are gaps of the answer. A name the schema does not have gives `null`. The request asks the session for usage rows, as every usage request does, so the first one makes the workspace pass run again with them.

## The call hierarchy

**Prepare.** The item is the routine or program that the name at the cursor
refers to. On another name, or on no name, the item is the routine that holds
the cursor: a procedure, function, method, constructor, destructor, property
or `ON` trigger. Outside every routine, the item is the program or class file
itself. In an include analysed alone there is no file item.

**Outgoing calls.** The calls in the body of the item, from the static call
graph (`oxabl_index::calls::FileCalls`): `RUN`, user-defined function calls
and method calls. Go to definition resolves each call. A call in a nested
routine (an `ON` trigger in a procedure) belongs to that routine. The calls of
a program or class file are the calls outside every routine.

A call that does not resolve is an item too. Its kind is `Null`, its name is
the name written or the text of the call (`RUN VALUE(cName)`), its detail
starts with `unresolved:` and says why, and it is placed at the call. It has
no calls of its own. A call is never left out because it does not resolve.

| Call | Detail |
| --- | --- |
| `RUN VALUE(...)`, `DYNAMIC-FUNCTION`, `DYNAMIC-INVOKE`, `DYNAMIC-NEW` | `the target is computed at run time` |
| `RUN p IN h` where `h` is not set by one `RUN ... PERSISTENT SET` | `it runs through a handle that oxabl cannot follow` |
| `RUN SUPER`, a routine declared `IN SUPER` | `a super procedure supplies it at run time` |
| `PUBLISH` | `PUBLISH: the subscribers are known at run time` |
| A method of an object whose class oxabl does not know | `a method of an object whose class oxabl does not know` |
| A `RUN` target that no file on the include path supplies | `no file on the include path supplies it` |
| `PROCEDURE p EXTERNAL` | `a routine of a shared library` (kind `Function`) |

A name that more than one file supplies gives one item for each file, with
the detail `one of N targets the name can mean`.

**Incoming calls.** The references of the item, grouped by the routine that
holds each one, or by the program or class file for code outside every
routine. The search goes where the references of the item go. For a class
file item, they are the places that name the class.

An internal procedure that its program does not declare (a super procedure
supplies it) has no known calls: its outgoing calls are an `incomplete` item
that says so.

**Item data.** The server puts what it needs to answer for an item in the
item's `data`: the unit to analyse, the file, the name, the kind and the byte
spans. A client must send the item back as it got it.

## An incomplete answer says so

An answer that can miss something is never shown as a complete answer. The
reasons, each a line of text, are the *gaps* of the answer. A gap is of one of
two kinds.

**Gaps of the referent** are facts of this name or this answer:

- References in other files that may name the referent and did not resolve.
- Calls in the searched files of a routine with the referent's name, through
  a handle, a super procedure or an object whose class oxabl does not know.
  Any of them can call the referent.
- The search stopped at 2000 files.
- A searched file that could not be analysed (also when its analysis panics:
  that costs the file, not the request).
- A unit with more than 20000 calls (`oxabl_index::calls::MAX_SITES`): the
  rest of its calls are not listed, and a call through a handle after the
  limit is not resolved.
- A shared variable (or other shared object), or a field of a shared
  temp-table: the programs that define it `SHARED` are not searched.
- A class member whose declaration is not placed.
- Names spelled like the referent (`name`, `x.name`, `x:name`) that did not
  resolve in a searched unit, such as an unqualified database field that the
  analysis does not tie to its table: any of them can mean it. A place that
  another site resolves (the qualified `tt.field` of a temp-table) is not
  counted.
- No include path is configured: other files are not searched. This is the
  refusal of `oxabl/impact`.
- The workspace index is not ready or out of date. A pass whose files changed
  is run again once. When it is still out of date, or edits replaced each
  pass, it is a gap.
- A unit with a parse error: the analysis of a damaged statement can lack its
  names. The gap names the file that holds the first error (an include, when
  the error is in one).
- A referent that text which oxabl skips can name. The parser recognizes some
  statements (`PROMPT-FOR`, `ENABLE`, `DEFINE FRAME`, `UNDERLINE`) and some
  clauses but does not model them, so the names in them are not sites. It also
  reads some text and drops it. The parser records the range of each of
  these: the joined tables and the `BY`, `WHILE` and `WITH` clauses of a
  `FOR EACH`, a `FIELDS` or `EXCEPT` list of a record phrase, the `EXCEPT` or
  `USING` list of `BUFFER-COPY` and `BUFFER-COMPARE`, the tokens that a
  `DEFINE TEMP-TABLE` or `DEFINE DATASET` skips (`LIKE t EXCEPT f`), a
  `PRESELECT` phrase, the tail of `DISPLAY ... WITH FRAME`, and each
  expression that a statement parses and does not keep (an `INITIAL` value
  before `AS`, a `WHEN` condition of an `ASSIGN`, the parent table of
  `CAN-FIND(t OF p)`). The gap shows when a recorded range has a word that is
  the name, outside string literals. For a field, a table or a buffer, an
  abbreviation of the name of three letters or more counts too. A word that is
  the name of the table, and also the start of the name of a field, counts for
  the field. The gap can show when the word means something else. The gap
  names the referent and the file that wrote the text.
- A place that names the referent in text no file writes and no reference
  can stand for, and a place that the client cannot be shown because the text
  of its file could not be read.

A gap that many files give (parse errors, skipped text, names that did not
resolve) is one line that counts the files and names one, for example `50
file(s) have parse errors, such as dam00.p`. The text of an answer does not
grow with the number of files. A file that several units include counts once.
Parse errors and skipped text name the file that wrote them; the other two
kinds name the unit.

Like the others, the gaps "no include path is configured" and "the workspace
index is not ready or out of date" are shown on each request that has them:
they leave out or date the whole search of other files.

**Standing gaps** are the same for every request in the workspace, and each
says that only a part of the search can be short:

- Files of the workspace that could not be analysed, or whose dependency set
  is incomplete: they can hold a reference that the graph does not show. Each
  standing line names the first three files with their reason in plain words
  and `and N more`. When the search asks only which units include include
  files (a non-routine, non-member name declared in or placed in an include),
  only files that can hide a missing include edge to those files count
  (`ReverseGraph::include_blockers`): unanalysed files, files with an
  unreadable include (`UnreadableInclude`) or preprocessor loss
  (`PreprocessorLoss`), and every file with an unresolved include
  (`UnresolvedInclude`). The name of an unresolved include never narrows the
  answer: the file that it names is outside the view of oxabl, and it can
  include any of the edited include files, directly or through other files.
  The reason names the include as written. Files degraded only by
  `ParseRecovered` or `UnmodelledStatement` do not count for that question
  because include edges come from the preprocessor, which ran to the end.
  The set does not depend on which include files the search read, so an
  include place that only a remote unit shows adds no file to it, and a rename
  and find references report the same files for the same workspace. Searches that read
  program, routine, class, member or table edges still count every unanalysed
  and every degraded file of the workspace.
- The files among them that oxabl knows it cannot read in full are one line
  of their own, `N file(s) of the workspace cannot be read in full`: an
  encrypted or unreadable file, a file with an include that is encrypted or
  unreadable, and a file with an include written as a plain name that no
  include path holds (`BlockingFile::unreadable`). An include whose name a
  preprocessor value computes, or that does not close, is a doubt and stays
  on the other lines. A rename skips these files and names them
  (`docs/design/rename.md`).
- For an internal procedure or function: a `RUN ... IN h` where a file gets
  `h` from somewhere else (a parameter, a shared variable, `SESSION`) is not
  followed.

The protocol has no field for an incomplete answer, so the server uses the
most visible place that it can without a message on every request:

- **References.** The locations that were found. The gaps of the referent come
  as a `window/showMessage` warning, also sent as `window/logMessage`:
  `oxabl: references may be incomplete: <gaps>`. A list of locations has no
  place for a note, and an error would hide the part that is known. A
  standing gap goes to `window/logMessage` once per session: a real workspace
  almost always has a file with a missing include, and a warning on every
  request would teach the user to ignore it.
- **Call hierarchy.** The first call of the answer is an item named
  `incomplete`, of kind `Null`, at the item that was asked about, with every
  gap (both kinds) as its detail. It has no calls of its own. The gaps of the
  referent also come as the warning above.

## Known limits

- A dynamic call (`RUN VALUE`, `DYNAMIC-FUNCTION`, `DYNAMIC-INVOKE`, `PUBLISH`)
  can call any routine. Outgoing calls show it; incoming calls cannot.
- A method call refers to each overload of the name, also an overload that an
  include of the class writes, so the references of one overload include the
  calls of the others. From a call, each overload's declaration is listed. From
  a declaration, in the class text or in an include, only that declaration is
  listed, with every call.
- `NEW` (a constructor call) is not an outgoing call.
- The units that use a shared variable are not searched (a gap says so).
- Text in an `&IF` branch that the preprocessor did not take is not analysed.
- A clause that the parser skips and does not record is not a site and gives
  no gap. The list in "Gaps" above is the list of the clauses that it records.
  The `BY`, `WHILE` and joined `WHERE` expressions of a `FOR EACH` are a gap,
  not sites, so a field or a table whose name is also a clause word (`Title`,
  `Width`) gives the warning in a file with such a clause.
- A call of a routine in skipped text is not found. The references and the
  incoming calls of the routine show the gap.

## Cost

Each request analyses the unit that asks again (expand, parse, resolve; no type
check). A search over other files analyses each of them the same way, on
the shared pool, and reads the outline of each file a resolution names once
per file. A lookup of the name at an offset, of the call
that holds a `RUN` name and of the routine that holds a call is a binary
search; the declared symbols and each callee's item are built once per
request. A referent that every use writes in full (a variable, a routine, a
member; not a field, table, buffer, temp-table, class or program, which can be
abbreviated or written as a short name or a path) is resolved only at the sites
whose text holds its name. A class file with no `{` is not expanded to find its
members: its own outline shows them. So the references of a local variable in a
unit that calls a method of each of 200 classes cost about 30 ms against 13 ms
for a unit of that size that calls none (debug build); the test
`a_local_name_costs_no_resolution_of_class_calls` pins it. So a unit costs
about linear time in its sites and calls: the
outgoing calls of a program with N variables and N calls take 0.10 to 0.16 s
for N = 2,000 and 0.9 to 1.2 s for N = 16,000 (release, a loaded machine), and
the test `outgoing_calls_cost_about_linear_time_in_the_calls` fails when 16
times the calls cost more than 40 times the time. Nothing is memoized between
requests. The reference lenses of a file share one search: each other file
is analysed once for all of them (`docs/design/reference-lenses.md`), and the
targets of its sites and the places of its declarations are found once for
all the declarations (`oxabl_pipeline::ReferenceMemo`). The first request
that searches other files waits for the workspace pass that
`workspace/symbol` and `oxabl/impact` also wait for.

Measured with a release build on 16 threads, over a generated workspace of
small programs (each about 50 lines, with an include, a class reference and
eight internal procedures):

| Workspace | Request | Time |
| --- | --- | --- |
| 5,000 programs, 1,000 of them run one program | First references of the program (with the workspace pass) | 0.54 s |
| | Next references of the program (1,000 locations) | 0.14 s |
| | Incoming calls of the program (1,000 callers) | 0.30 s |
| 20,000 programs, 4,000 of them run one program | First references of the program (with the workspace pass) | 1.9 s |
| | Next references (stops at 2,000 files, and says so) | 0.3 s |
| | Incoming calls (stops at 2,000 files, and says so) | 0.7 s |
| | References of a method that 100 files call | 0.06 s |

A real program is larger than these, so a search over 2,000 real files takes
longer. The limit bounds the work of one request.

Rename uses this search and refuses on any of its gaps (`docs/design/rename.md`). A call with a computed name is no gap for a rename: it only warns of it.

## Reference-count lenses

The code lenses with the count of references (`docs/design/reference-lenses.md`)
run this search for one declaration. Their count is the length of the
references answer without the declaration, and the gaps of the referent mark it
as incomplete. So does a call of the workspace that no search follows (see the
table in that document): every procedure and function is marked, and a program,
class or member when such a call can reach it. Find references does not show
these marks.

## Members that nothing calls

`oxabl unused [FILE]... [--root <dir>] [--json]` reports the internal procedures and functions, and the public and protected methods, properties and variables of classes, that this search gives no use of (`oxabl_daemon::tools::unused_members`). A rule of `oxabl check` cannot say this, because it sees one unit.

A use is any place that find references gives, apart from the declaration and the places inside it: a routine that only calls itself has no caller. Each row has one of two answers. `uncalled`: nothing calls it. `incomplete`: nothing calls it, but the row lists why something can all the same:

- each gap of the references answer and each call of the workspace that no search follows (the two sections above), except a file that oxabl cannot read (below), and an index that is out of date or was not built, such as with no include path;
- a method or property that overrides or implements a member of a supertype, or that oxabl cannot tell about (`may_override`, the hierarchy search). A property has no super-member lookup, so each property of a class with a parent or an interface has this reason;
- a method that a class which names its class overrides by name, and an abstract method;
- an annotation before the declaration, an OCX event procedure, and a procedure or function of an AppBuilder file (`&ANALYZE-SUSPEND`): a framework can run it.

A file that oxabl cannot analyse, or that has an include that does not resolve or cannot be read, a parse error, or text that the preprocessor drops without the facts to decide, can call any routine or member. In a large workspace such a file almost always exists, and a reason on every row would say nothing about a row. So the report says it once: a note gives the count of these files and the first of them in path order, and `--json` also gives them as `unread_files` (`count`, `first`; `null` when there is none). A row with no other reason is `uncalled`. A gap that names the row's own name, such as a name that did not resolve, stays on the row.

Constructors, destructors, private members and interface members are not reported. A class event method `Subscribe` or `Unsubscribe` that names its handler by the method name (`SUBSCRIBE(onSaved)`, `SUBSCRIBE(oOther:onSaved)`) is a use of the method, so find references, rename and this report count it. A method of a class that has one of these names takes a value, and its argument is read as one.

Callers outside the workspace are never known, and the report says so. `[workspace.unused]` names the entry points to leave out: `entry_files` (globs, as `[workspace.sources].exclude`) and `entry_names` (globs over names, in any case). The files of `[build].entry_classes` are entry files too.

The cost is one analysis of each file that declares something, and one more of each file that can name a member which its own unit does not use, whatever the number of members. A file that declares a method or property with no use is analysed once more for the supertype question. `--json` gives `searched_files` and `analyses`.

## The call map of one file

`oxabl explain --calls <file>[:line] [--json]` shows how the routines of one file are connected (`oxabl_pipeline`, `call_map.rs`). It runs no search of its own and reads no other file for callers:

- the routines and their calls are the units of the effect model, so a call target is the one `explain` and the call graph give;
- the buffers are the reads and references of the scope analysis. A buffer is shared when the file level owns it. The analysis skips `EMPTY TEMP-TABLE`, so the map reads that statement from the tokens;
- the classes are the `NEW` expressions.

`Class:Method()` with the name of the file's own class is a call inside the file; the call graph leaves it unresolved. A property access and a callback that `SUBSCRIBE` names make no edge. A call by name reaches each declaration of the name in the file, and the edge says that it is one of several. A name with no body in the file, such as an abstract method, is an unresolved call. Lines are lines of the root file: text of an include counts at its reference.

The map is for one file, so it has no search gaps. It says `incomplete` for the file after a recovered parse, an include that did not expand or more calls than the call extraction holds, and for a routine with the reasons of the effect model. The skill (`crates/oxabl/skill/references/explain.md`) gives the text and JSON forms.

## Tests

`crates/oxabl/tests/cli_tests/explain_calls_cli.rs` tests `oxabl explain --calls` through the binary.

`crates/oxabl/tests/cli_tests/unused_cli.rs` tests `oxabl unused` through the binary.

`crates/oxabl/tests/lsp_tests/builtin_references_lsp.rs` tests the built-in
names through `oxabl lsp` on a workspace of four files: the family of a method
(a `CATCH` variable of the interface type, a variable of the class that
implements it, a user subclass, and not the method of an unrelated workspace
class), a property, an overload set, an enum member, a member of
`Progress.Lang.Object`, a type (a header, a bare name under `USING`, `NEW`),
`includeDeclaration`, that the search analyses only the files that hold the id
(a test build counts the navigation models under the label of each file), that
no file under the sources of the installation is searched, an edit that adds or
drops a use, a file with a parse error, and that a workspace method of the same
name has its own references with no gap.

`crates/oxabl/tests/lsp_tests/references_lsp.rs` runs the real `oxabl lsp` over stdio:
local names and names declared in an include, a program, an internal procedure
and a method in files that are not open, the call hierarchy in both
directions, dynamic calls as unresolved items, enum members, members and
procedures written in includes, a name a `{&name}` substitution writes, the
places that name a class, a method's own variable, shared variables, database
fields, include variables, the search limit, cancellation, an index made out of
date on disk, and the gaps (no include path, a file with an incomplete
dependency set, logged once per session, a unit with more than 20000 calls,
a searched file whose analysis panics, a procedure a super procedure
supplies, a name like the referent that did not resolve, a field of a shared
temp-table), overloads split between a class and its include, a qualified
temp-table field with no false gap, several requests after one change that
share one pass, a field of a `LIKE` temp-table, qualified or bare, kept apart
from the database field, a unit with a parse error and a name in a statement
that oxabl does not model (both are gaps), a field, a temp-table field, a
buffer, a routine or a variable named in a statement or a clause that oxabl
does not model or reads and drops (a gap, also for the incoming calls), a
name in a string literal of such text (no gap), a temp-table or a dataset named in a parameter or a dataset
definition, 50 damaged files that give one short gap, a damaged or skipped
include that three units share (one file), the folds of the gaps of unmodelled
text and of names that did not resolve, an abbreviated field name (the rule of
three letters), a cancel
during the workspace pass and between files, the cost of outgoing calls as a
unit grows, and the cost of a
local name in a unit that calls many classes. The `references` scenario of
`clients/vscode/test/e2e` shows both features in a real VS Code.
