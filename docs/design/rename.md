# Rename symbol

`oxabl lsp` answers `textDocument/prepareRename` and `textDocument/rename`, for an ABL document and for a `.df` document. `oxabl rename FILE:LINE:COLUMN NEWNAME` makes the same edit from the command line and writes the files; `FILE` can be a `.df` file.

A rename edits each place that find references lists (`docs/design/references.md`). It is safe only when that list is complete. A rename is **best effort for the files that oxabl cannot read, and fails closed on every doubt about the files that it reads**:

- A file that oxabl knows it cannot read in full is skipped and named (see "Files that a rename skips"). The rename edits the other files. A use of the name in a skipped file is not changed.
- Code that names something at run time is the risk of the code that does it. A call with a computed name and a string that can hold the name do not stop a rename: it warns of them ("Calls and strings that name at run time").
- When the list can be short for another reason, or the edit can change the meaning of the code, it makes no edit and the answer names each reason. It never renames a part of the uses that it can see.

The code is in `oxabl_pipeline::rename` (what one unit says), `oxabl_daemon::rename` (the search and the judgement), `oxabl_daemon::hierarchy::member_family` (overrides and implementations), `oxabl_lsp::rename` (the requests) and `crates/oxabl/src/rename_cmd.rs` (the command).

## What can be renamed

| The name is | Result |
| --- | --- |
| A variable, parameter, buffer, temp-table, temp-table field, dataset, data source, query, stream or frame | Renamed |
| An internal procedure or a user-defined function | Renamed in its program and in each program that runs it |
| A method, property, event or data member (class variable) of a class | Renamed with the members of the same name that it overrides, implements, or that override or implement it, and each use (see "Members of a class") |
| A name declared in an include file | Renamed in the include, and each unit that includes it changes with it. The server shows a message that names the include files |
| A database table or field | Renamed in the `.df` files and in the code (see "Database tables and fields") |
| A field that a temp-table copies with `LIKE` | Refused: it keeps the name of the database field |
| A class or an interface that a `.cls` file of the workspace declares | Renamed with its file and each use (see "Classes and interfaces") |
| A program (`.p`, `.w`) of the workspace, from a place that runs it | Renamed with its file and each place that names it (see "Programs") |
| An enum | Refused: its rename is not done |
| A type or a member of the built-in classes of Progress (`Progress.Lang.AppError`, `GetMessage` of an error) | Refused: the name is built in. No file of the workspace declares it, and its uses are searched by the id of its row (`docs/design/references.md`, "Built-in names"). A method of a workspace class that has the same name is its own name and is renamed |
| Anything else (a label, a preprocessor name, a keyword) | Refused |

The new name is kept as typed. `prepareRename` gives the range and the text of the name at the cursor.

## Members of a class

The members of one name that must change together are the member family (`oxabl_daemon::hierarchy::member_family`). The walk starts at the class that declares the member and goes up and down the type hierarchy index.

- A method, property or event that is neither `STATIC` nor `PRIVATE` joins each non-private method, property or event of its name in a class above or below it. All overloads of the name go together.
- Each subtype of a class of the family inherits the member, also when it declares nothing. So the walk also goes up from each subtype: an interface that such a subtype implements with the inherited member is in the family, and so are the other classes that implement it.
- A data member (a class variable) overrides nothing and implements nothing. A `PRIVATE` or `STATIC` member does not either. Their family is their own class. A private member of another class of the hierarchy is another name, and it is not renamed.
- The walk goes up and down for every member, also one with no family, to find what the new name meets.
- ABL names a class event only before `:Publish()`, `:Subscribe()` and `:Unsubscribe()`. The resolver reads an event there: a bare name, `THIS-OBJECT:Name`, `object:Name`, and `Class:Name` for a static event. A variable or a buffer of the name comes first.
- A name in the string of `DYNAMIC-INVOKE`, `DYNAMIC-PROPERTY` or a reflection method is not edited: oxabl does not prove the class of the object. The rename warns of the string, as of a computed name ("Calls and strings that name at run time").

A member rename refuses when:

- A class above a class that has the member is a built-in type that can declare the old or the new name, a .NET type, or does not resolve. For a subtype that only inherits the member, a built-in type whose member list the catalog holds in full and that has no member of the name is no reason.
- A class of the hierarchy already has a member of the new name. Two cases compile on OpenEdge 12.8.9 and are no reason: a data member may have the name of a method of its hierarchy, and a private data member or method may have the name of a private member of a superclass (so also of a subclass). A data member with the name of a protected or public one is error 12731, and a private method with the name of a public one is error 12998.
- A method is renamed from or to a method of `Progress.Lang.Object` (`ToString`, `Equals`, `GetClass`, `Clone`). A data member, a property and an event may have these names.
- A property or a data member is renamed, and its class or a subclass is `SERIALIZABLE`. The name is part of the serialized form of the object, so data that was written with the old name, and a program that has the old class, can fail to read it. Oxabl sees neither of them, and no OpenEdge run in this repository says what a reader does then. So the rename refuses, and does not only report it. `NON-SERIALIZABLE` on a data member is not read: it refuses too.

## Classes and interfaces

A rename of a class or an interface changes the last part of its name. It starts at the header, at any use, or at the name of a constructor or a destructor. The package stays, and the file stays in its directory. A change of the package is not part of this: it moves the file, and it changes which unqualified names resolve in the class itself and in each file that imports the old or the new package.

### What is edited

- The name in the `CLASS` or `INTERFACE` header, and the names of the constructors and the destructor.
- Each use that find references lists: `USING`, `INHERITS`, `IMPLEMENTS`, `NEW`, `CAST`, `TYPE-OF`, a static use, and the type of a variable, parameter, property, field, event signature or return value. In a qualified name only the last part changes.
- In the class file and its includes, an unqualified name of the class that oxabl resolves to nothing (`DEFINE VARIABLE o AS Cart` in `Cart.cls` with no `USING`).
- A string that is the full name, as the argument of `GetClass("shop.order.Cart")` or `DYNAMIC-NEW "shop.order.Cart"`.
- The file: `Cart.cls` becomes `Trolley.cls`.

### The file

The language server puts the text edits and then a `RenameFile` operation in `documentChanges`. It refuses the rename for a client that does not take `documentChanges` with the `rename` resource operation: the client would change the text and keep the old file name. `oxabl rename` writes the texts and then moves the file; when the move fails, it puts every file back. It prints `moved OLD to NEW` on stderr, and lists the file by its new path. With `--check` it prints `would move OLD to NEW`.

### What makes it refuse

The reasons of every rename apply ("What makes a rename refuse"). Each file of the workspace is also read as tokens, whether or not it depends on the class. A string that can mean the class and that is not edited only warns ("Calls and strings that name at run time").

- A string that can mean the class in the body of a preprocessor definition: a `{&...}` that expands it writes the name where a rename cannot change it.
- A word in a searched unit that spells the old name and that oxabl binds to no other declaration and does not edit. In a file that the search does not read, the full name of a class of a package written in code, except in a `USING` statement, which is edited. A `USING` there whose name a preprocessor reference writes in part, and that ends in the name of the class, refuses.
- A reference to the name that does not resolve in a file that the search does not read. In a file that it reads, each word is judged by the rule above.
- The same class at two places of the PROPATH: another `.cls` or `.r` at the same path below an include directory. A `.r` next to the renamed file is its own build output.
- A class of the new name: the new file exists, or a `.cls` or `.r` of the new full name is below an include directory. When only the case changes and the file system does not tell case apart, the rename refuses with that reason. So does another file at one of these paths whose name differs only in case (`TROLLEY.cls` for `Trolley`), on each system: it is the same file on Windows.
- A place that gets the new name unqualified, in a unit whose `USING` statements can reach another type of that name (a class of the workspace, a built-in type, or a .NET assembly).
- A `SERIALIZABLE` class: its name is part of the serialized form of its objects, for the reason that "Members of a class" gives for a property.
- An `oxabl.toml` that names the class or its file.
- A file whose name is not the name that the header declares.

A class cannot name itself by its unqualified name with no `USING` (OpenEdge 12.8.9, error 5638). The rename edits such a name all the same: the edit is harmless, and the file did not compile before the rename.

## Programs

A rename of a program changes the name of its file without the extension. It starts at a `RUN` that names the program: a program has no name in its own text. The new name is a name without a path and without an extension. The directory and the extension stay.

The names of a program are paths, so this rename does not ask what each unit declares. The search of find references gives the `RUN` sites, which oxabl resolves over the include directories. Then oxabl reads the text of each file of the workspace, without its comments, and each `.df` file. Each place that can mean the program must be one that the rename edits. Each other one is a reason.

### What is edited

- The name in each `RUN` that find references lists, also `PERSISTENT`, `ON SERVER`, a `PERSISTENT RUN` of a trigger, and a path with `\` or in another case. The path and the extension stay as the statement wrote them.
- An include reference that names the program (`{lib/worker.p}`).
- In the file of the program: a `RUN` that writes its path below an include directory. Find references does not list a program that runs itself.
- A `RUN VALUE` whose string is the path of the program below an include directory, with its extension, and that has no `IN`: `RUN VALUE("lib/worker.p")`.
- A string in `oxabl.toml` that is the path of the program below the workspace root (a key or a value of `[build].encrypted_reads`, an entry of `[workspace.unused].entry_files`).
- The file, as for a class ("The file").

### What can mean the program

A written path can mean the program when its last part is the name, with the extension of the program, with `.r`, or with none, and its directories are the last directories of the program. A directory that a preprocessor reference or a `.` part writes matches each directory. A path that is another file of the workspace below an include directory means that file and not the program. A name with no extension counts only when it has a directory of the program, or in a string: when the string writes a path, or when the name is the whole string or one item of a comma list, with or without `*` around it (`MATCHES "*worker*"`). `worker` alone in code is a table, a variable or an internal procedure.

### What makes it refuse

The reasons of the search apply ("What makes a rename refuse"): a `RUN` of r-code of the program, a file that oxabl cannot follow and each gap about the files of the workspace. The reasons about declared names (a branch that is not compiled, a collision) do not apply: the rules below replace them. A string of the code that can mean the program, or the new name, only warns ("Calls and strings that name at run time"). So does a `RUN VALUE` whose argument is not one string.

- A place that can mean the program and that the rename does not edit, other than such a string: a `.df` trigger, code in a branch that is not compiled, a preprocessor definition, a `RUN` that did not resolve, a `COMPILE` statement (also with a string, because oxabl does not model the statement), or `oxabl.toml` with a path that is not exactly that of the program.
- A `.p`, `.w` or `.r` at the same path below another include directory.
- A `.wrx` file next to a `.w`: it holds the control data of the window, and the rename does not move it.
- A file with the new name exists, or a program of the new name is at the same path below an include directory, also when its name differs from the new name only in case (`Helper.p` for `helper`).
- A place that can mean the new name already, other than a string of the code: it would start to run this program.
- A `RUN` with no extension and no path gets the new name, and a file of the workspace declares a routine of that name: the `RUN` would run the routine.

Callers outside the workspace (a menu table, a batch script, an AppServer client) are not seen. A file that no program includes is not read.

## Database tables and fields

A table or a field of the schema is renamed from a name in a configured `.df` file (`textDocument/rename` on the header name, the `OF` or `ON` table, or an `INDEX-FIELD` name; or `oxabl rename db/shop.df:LINE:COLUMN`) and from a use in code (a table name, a qualified field, an abbreviation). One request edits the `.df` and the code. `prepareRename` of a table or field gives the name at the cursor at once, from the analysis of the one unit (and the tree of a `.df` document): it waits for no workspace pass and no usage index, and every refusal comes with the rename itself. An index and a sequence are not renamed: `prepareRename` gives `null` and a rename is refused. A `.df` file that `[workspace.schema].files` does not name is not a schema file of the code: `prepareRename` gives `null` there and a rename is refused with the reason "not a configured schema file".

The code is in `oxabl_daemon::rename::schema` (the new name, the usage rows, the `.df` edit) over the search of `ReferenceQuery::RenameSchema`, and `oxabl_pipeline::rename::schema` (what one unit says).

With two or more databases the rename changes the object of one database: the one of the use, or of the `.df` document. A `.df` file that several databases load renames it in each of them. `docs/design/multi-database.md` ("Rename") has the refusals that this adds.

### What is edited

- **The `.df`.** With `[workspace.schema].delta = "db/delta.df"` set (the path must be one of `files`, and the file must load after every file that names the object), the rename appends one directive to that file, before its trailer: `RENAME TABLE "a" TO "b"` or `RENAME FIELD "f" OF "t" TO "g"`. A rename to the same name with another case is a rename in place; with a delta file it is refused, because no OpenEdge run has confirmed that a load takes a `RENAME` to a name that differs only in case (step DL12 of `docs/design/schema-diff.md`, pending). The base files are not edited. This is the way that the documentation shows first. Without the key, the rename edits the `ADD` directives in place (`DfEdit::Rename` of the edit engine, `docs/design/schema-edit.md`): the header names, each `OF` and `ON`, and the `INDEX-FIELD` names of the table. An index that has the field's name keeps its own name. The label of the editor edit (the change annotation) and the first lines of `oxabl rename` say which of the two the rename did. The edit engine corrects the count of the trailer when it was right.
- **The code.** Every static use: each statement and each qualifier that names a table, each qualified or bare name of a field, a use in an include (the include is edited once, and a message names it). A use that is written as an abbreviation (`customer.CustNa`, `FOR EACH custom`) gets the whole new name: the edit replaces the written part. A buffer that a record phrase makes for an abbreviated table name (`FOR EACH custom`) is the table's own name, and so are its uses (`custom.CustName`); a buffer that a `DEFINE BUFFER` names is a name of its own and is not touched. In a written qualified name the edit is at the last part, which the lookup of that name answers for: the parts before it are qualifiers, also when one is spelled like the object (a database or an alias named as its table, or `stamp.stamp`), and a database name in front of a name that resolved is no use that did not resolve.
- **The dump name.** A `RENAME TABLE` directive does not change the dump name of the table, so with a delta file it stays the old name (step RN02, OpenEdge 12.8.9). In place the result depends on the `ADD TABLE`: one that sets `DUMP-NAME` keeps its line, so the dump name stays; one that sets none has the table name for its dump name when the loader reads it, so the dump name becomes the new name. The rename writes no `UPDATE TABLE ... DUMP-NAME` in either mode. The label says which of the two holds.
- **The index of a field.** The `INDEX-FIELD` names of the table follow a field rename in the `.df` (step RN03).

### What this rests on in OpenEdge

Run on OpenEdge 12.8.9. Each row is a result that a rule of the rename takes as given.

| Step | Result | Used by |
| --- | --- | --- |
| RN01 | The rename hint line of a sequence is `S,old,new`, and the delta line is `RENAME SEQUENCE "old" TO "new"` | Not used: a sequence is not renamed yet. The hint reader of `oxabl db diff` reads it |
| RN02 | After `RENAME TABLE "a" TO "b"` the dump name of the table stays `a` | The rename writes no `UPDATE ... DUMP-NAME`; the label says that the dump name stays with a delta file or an `ADD` that sets `DUMP-NAME`, and that it becomes the new name for an `ADD` that sets none |
| RN03 | After `RENAME FIELD "f" OF "t" TO "g"` an index that used `f` names `g` | An in-place rename edits the `INDEX-FIELD` names of the table; a delta relies on the load |
| WI02 | After a table rename every program that names the old name fails to compile (error 725) | The rename edits every static use, an abbreviated one with the whole new name, and refuses when a use can be left |

### What is listed and not changed

A place that can name the object at run time is not changed and does not refuse the rename: a string that holds the old name as a word (`BUFFER-FIELD("CustName")`, a query string), a dynamic query or buffer, and a field named at run time (the dynamic rows of the gaps of the usage index of the last workspace pass). The language server puts them in a change annotation with `needsConfirmation: true` on the edit of the `.df`: the label says how the `.df` changed, the description names the first three and the count and lists each place (at most 1,000). The full list is in `window/logMessage`, and a client with no annotation support gets a `window/showMessage` too. `oxabl rename` prints them on stderr. This is the one exception to "fails closed on every doubt": every other gap (an unanalysed file, a lost include, a recovered parse, a statement that oxabl does not model, a name that no file wrote) refuses as before.

A validation message (`VALMSG`), a trigger procedure name and an annotation of the schema that hold the old name as a word are not changed either. They are listed in the same annotation as `not changed`. A `VALEXP` that holds the old name as a word, or as a proper start of it (ABL takes an abbreviated name), refuses the rename: it is an expression that the schema evaluates. This holds in every configured file, also in one that has no directive of the object, and when the value starts on the line after the keyword. An expression that holds a short word (`or`, `no`) that starts the old name refuses too: the refusal fails closed, and the message names the place to change by hand.

A field that has no `LABEL` and no `COLUMN-LABEL` shows its name as its label, so the label changes with the rename. The summary says so.

### What makes it refuse

Each reason is a line of the message, and a test goes red when its check is removed.

- The new name is not a schema name (`oxabl_schema::check_schema_name`: empty, over 32 characters, a first or other character the dictionary refuses), is an ABL keyword or a legal abbreviation of one, or is the name of another table (for a table) or of another field of the table (for a field).
- The new name makes a use that is written short ambiguous, or means the new name where it meant another one (`UsageIndex::abbreviation_conflicts`, from the last workspace pass): `customer.Reg` for `Region` when a field `Regional` appears. A use of the renamed object itself is no conflict: it gets the whole new name. An unqualified use of another table that can mean either is refused too: the compiler's answer is not known.
- A use that the usage rows of the pass hold and that the search of the rename did not place (`unplaced_names`): the two analyses must agree on each place that writes the name.
- A name that the new name hides or joins in a unit that reads the table, a unit that writes the new name already, and the other reasons of a unit (`collision`, `writes_identifier`).
- For a field: a `BUFFER-COPY` or `BUFFER-COMPARE` in a unit that reads the table (it matches fields by name), and a use of the copy of the field in a temp-table or a buffer that is `LIKE` the table (the copy takes the new name from the schema, and the search does not follow it). A `BUFFER-COPY` in a program that reads another table is no reason.
- An identifier that is a proper start of the old name and that no place of the search covers (an unqualified abbreviated field of a `WHERE`): it is an abbreviation that the search did not resolve, and a rename would leave it. A database or an alias that a dot joins to a table of that database is not one, whatever it starts with (`ord.order`).
- A preprocessor definition or an inactive branch that holds the old or the new name, and every gap of the search and of the usage rows that is not a dynamic access. A gap of the usage rows names the first three files that have it and the count; the full list is in `window/logMessage` (and on stderr of `oxabl rename`, past three).
- The `.df` side: a configured file with a parse error, with changes that are not saved in the editor, or (in place) that names the object with no `ADD` of it or with more than one; a delta file that is not one of `files`, or that loads before a file that names the object; an `oxabl.toml` that cannot be read or parsed when the rename runs (it can name a delta file, so the rename does not fall back to the in-place edit); a `VALEXP` that holds the name.

A rename that is refused makes no edit, and the message lists every reason.

### Known limits

- A table name that a preprocessor value builds in any file of the workspace (`FIND FIRST {&tbl}`) is a gap of the usage rows (`UnplacedName`) that does not say which table it is, so it refuses every rename of a table or field until the row can name its table.
- An unqualified abbreviation of a field (`WHERE CustNa = 1`) is never renamed; it refuses.
- A rename that starts at an abbreviated buffer name of a record phrase starts the rename of the table. A rename that starts at a `DEFINE BUFFER` name is the rename of that buffer.

## Files that a rename skips

Some files cannot be read by any tool: encrypted source, and a file that includes an encrypted include. A file that includes a file that no include path holds does not compile with the include paths of the workspace either. A rename that refused on each of them could never run in a workspace that has one. These files are no doubt about the text that oxabl reads, so a rename skips them:

- an encrypted file, or a file that the file system does not let oxabl read (`Unanalysed::cannot_be_read`);
- a file with an include that resolves to an encrypted or unreadable file (`UnreadableInclude`), at any depth;
- a file with an include written as a plain name that no include path holds (`UnresolvedInclude` with every row `AbsentFromWorkspace`), at any depth.

The whole file is skipped, also when its parse recovered or another include is missing: the lost text can cause both. The places that the search found in the file are still renamed. In a unit that the search reads and that is such a file, a parse error and a name that does not resolve are no reason (`Gap::unreadable`): they can come from the text that oxabl could not read. A place that the preprocessor writes and a statement that oxabl does not model stay reasons.

These files stay doubts, and refuse a rename: a file whose analysis failed or panicked, a file with an include whose name a preprocessor value computes (`{{&name}.i}`) or that does not close (`UnresolvedReason::Unknowable`), and a file that is degraded only by a parse error, an unmodelled statement or text that the preprocessor dropped. A class file that oxabl cannot read can hold a subtype; for a member rename it is skipped like a procedure.

The rename names each skipped file with its reason. The language server writes the list to `window/logMessage` at each rename, and shows a `window/showMessage` warning the first time a rename of a connection skips a file, not at each rename. `oxabl rename` prints the list to stderr and exits 0. Find references shows the same files as the standing gap `N file(s) of the workspace cannot be read in full` (`docs/design/references.md`).

## What makes a rename refuse

Each reason is a line of the error message, and a test breaks if the check is removed. A message lists at most 20 reasons.

- **The new name is not a name.** It must be one identifier that the lexer reads as one: it starts with a letter and has letters, digits and `# $ % & - _`. A reserved or unreserved keyword (`DEFINE`, `def`, `END`) is refused. It makes no difference if the name is spelled in upper case.
- **A gap of find references.** Every gap of the referent (`docs/design/references.md`, "An incomplete answer says so") is a reason, also a standing gap about files that could not be analysed or can hide a dependent. There are two exceptions: the standing line about a handle that a file gets from elsewhere is replaced by the check below, and the line about the files that oxabl cannot read in full is the list of skipped files (see above). When the search asks only which units include the include files of the edit (a variable, parameter, buffer, temp-table, field, dataset, data source, query, stream or frame declared in or used in an include), only workspace files that can hide a missing include edge to one of those include files count (`ReverseGraph::include_blockers`): files that could not be analysed (such as encrypted files or preprocessing failures), files with an unreadable include (`UnreadableInclude`) or preprocessor loss (`PreprocessorLoss`), and every file with an unresolved include (`UnresolvedInclude`). The name of an unresolved include never narrows the answer: the file that it names is outside the view of oxabl and can include an edited include file, directly or through other files. Files degraded only by `ParseRecovered` or `UnmodelledStatement` do not count for that question because include edges come from the preprocessor, which ran to the end. For other cross-file renames (routines, class members, programs, classes, tables), every unanalysed file and every degraded file of the workspace still counts. In both cases a file that oxabl cannot read in full is skipped, not counted. Each workspace-gap reason names the first three blocking files with their plain-words reason (such as `encrypted.p: could not be analysed (encrypted)` or `x.p: include \`{&name}.i\` did not resolve`) and `and N more`. The language server writes the full list of blocking files to `window/logMessage`, and `oxabl rename` prints the full list to stderr when more than three files block the rename.
- **A call that can reach the name, that oxabl sees and cannot edit.** A call with a computed name and a string are not among these: they only warn ("Calls and strings that name at run time").
  - A file that oxabl reads and cannot follow (a parse error, an include whose name is computed, text that the preprocessor dropped). A file that oxabl cannot read is skipped instead.
  - Callers that are not in the workspace are not seen: an AppServer client in another repository, r-code with no source on the include path, a framework whose source is not there. The rename trusts that the workspace holds every caller, and a name that such a caller runs by a string breaks with no warning.
  - For a routine, a `RUN name IN handle` or a call of a super procedure where the file does not follow the handle, when it names the routine (`oxabl_index::calls::DynamicCalls::unfollowed_names`). A call that names another routine does not stop the rename. A method call (`o:name()`) runs no procedure and no function, so it is no reason. In a class, `SUPER(...)` and `SUPER:name()` call a superclass, so they are no reason either.
  - For a routine, a `RUN` of r-code with the stem of the routine's program (`RUN lib.r PERSISTENT SET h`, then `RUN name IN h`): the search finds no `RUN` edge to the source, so the calls through `h` are not searched (`DynamicCalls::runs_rcode_of`). The `RUN` of r-code of the program itself is no spelling of the name, so a rename never edits it.
  - A static `ON ... PERSISTENT RUN name IN h` is read as a `RUN ... IN`, with the same handle rules.
  - For a routine, when the workspace calls `ADD-SUPER-PROCEDURE`: a plain `RUN name` of any file that declares no such routine, or a `RUN name IN h` whose handle is followed to another program. A super procedure can supply the routine (`supplied_by_super`).
  - The rules `unfollowed-handle-call` and `super-procedure` of the group `rename` report the calls through a handle and the super procedures at their places, and the refusal names the rule. `strict` does not turn the group on: a call through a handle is the usual way to call a library procedure, and a large codebase has thousands of them. The rules read `FileCalls::blockers`, which `FileCalls::extract` fills on the lines that set the flags of `DynamicCalls`. A string has no rule.
  - An event statement that starts a block body (`DO:`, `FOR EACH ...:`, `PROCEDURE p:`) is read like any other. The scans tell a method colon from a block colon by the white space after it (`after_attribute_colon`), as the compiler does: a colon followed by white space ends a statement or opens a block, and a block colon needs white space after it. With OpenEdge 12.8.9, `h = TEMP-TABLE tt: HANDLE.` and `MESSAGE h: NAME.` fail with error 199 ("Colon followed by white space terminates a statement"), and `FOR EACH tt:custName = "x". END.`, `DO:MESSAGE "d". END.` and `DO:SUBSCRIBE TO cEvt ANYWHERE. END.` fail with error 247. A program that compiles never has the other reading.
- **A file with two names.** A file that the rename writes and that the workspace also reaches by another path, through a symbolic link (of the file or of a directory above it): the search follows one name, so a unit that reaches the file by the other one would keep the old name. A link that the workspace names one way is renamed in and stays a link. A rename that moves a file also refuses when that file is a symbolic link. Hard links are not seen.
- **A place that the file does not write as the name.** Each span that the search returns must hold the whole old name. A use that a `{&name}` substitution writes, an abbreviation of a field name, and text that a preprocessor name builds make the rename refuse.
- **Text that can mean the old name and that the search does not read.** Each unit that the search reads is scanned for:
  - the old name as a word in a branch of `&IF` that the preprocessor does not compile now, in the unit or in an include (`ExpandedFile::skipped_text`): another set of values compiles it;
  - the old name as a word in the body of a `&GLOBAL-DEFINE`, `&SCOPED-DEFINE` or other directive of the unit or of an include it reads: a `{&define}` writes it where no rename can change it;
  - a `LIKE` that names the old name;
  - an include that a branch the preprocessor does not compile now includes: the include is found over the include paths and read for the old and the new name, and the includes it names in turn (at most 64 files, 4 deep). An include named by a preprocessor value, or one that is not found, is a reason;
  - for a field, an identifier that is a shorter start of the old name and that no declaration binds where it is written (`tt.custNa`, `custNa` in a `FOR EACH`, also as the first statement of a block). A word written with a qualifier counts whatever the qualifier is: the search does not resolve a field that is written as an abbreviation;
  - for a field, a `BUFFER-COPY` or `BUFFER-COMPARE`, as a statement or a method: they match fields by name;
  - for a temp-table, a buffer, a dataset or a field, a way to leave the unit: a `TABLE`, `TABLE-HANDLE`, `DATASET` or `DATASET-HANDLE` parameter, a `BUFFER` argument of a `RUN`, the `:HANDLE` of a temp-table, a buffer, a dataset, a data-source, a query or a browse (the handle of `THIS-PROCEDURE` or a frame is none), `WRITE-XML`, `WRITE-JSON`, `READ-XML`, `READ-JSON`, `:BUFFER-FIELD`, `:DEFAULT-BUFFER-HANDLE`, `:GET-BUFFER-HANDLE`, `:BUFFER-HANDLE` or `:TABLE-HANDLE`. Other code then reads its names at run time. The scan does not follow the handle, so any such form in a unit that the search reads is a reason.
- **The default label.** A variable, a parameter or a temp-table field that has no `LABEL`, no `COLUMN-LABEL` and no `LIKE` takes its name as its label. The rename refuses when any unit shows the name in `DISPLAY`, `UPDATE`, `SET`, `PROMPT-FOR`, `ENABLE`, `INSERT`, `DEFINE FRAME`, `FORM` or `DEFINE BROWSE`, or reads `:LABEL` or `:COLUMN-LABEL`, and the reason names the file and the line. The statement is found by walking back to its start, however long it is. A place counts when the search found it, or when it is spelled like the name and no other declaration binds it there (a local variable of the same spelling in another procedure does not). For a field, the name of its table, of a buffer of it, of a temp-table that is `LIKE` or `LIKE-SEQUENTIAL` it at any depth, or of a buffer of such a table (`DISPLAY tt`) shows all its fields. The tables and buffers come from the semantic model, not from the tokens, so every form that declares a buffer counts (`DEFINE BUFFER`, with or without `TEMP-TABLE`, `DEFINE PARAMETER BUFFER`, a class `PRIVATE` or `PROTECTED` buffer, a buffer of a buffer). A name that resolves to a table or buffer whose `LIKE` or `FOR` the model could not resolve may be one of them, so it counts, and so does a field whose own table the model does not find. A statement with `NO-LABELS` shows no label. A name with a label of its own, and a name that no statement shows, are renamed.
- **A name collision.** The new name is looked up from the innermost scope of each place in each unit that the search reads, in each namespace. A declared name there is a reason. This covers a name that an include brings into another unit, so an include that many units share is renamed only when the new name is free in all of them. A database table or a field with the new name is a reason too. For a member, a member of that name in any class of its hierarchy (and a built-in supertype that can declare it) is a reason. A respelling of the same name in another case is no collision.
- **A new name that the unit writes already.** The temp-table fields, the members of a superclass, the abbreviations of fields and the names of programs are not all in the scope tree. So a rename refuses when a searched unit writes the new name as an identifier, or in a branch that is not compiled. It also refuses a new name for a field that starts like another field of the same temp-table, or that another field starts like, and a new name for a routine that is the name of a program of the workspace.
- **An include that another unit binds to another declaration.** A place in an include is edited for each unit that includes it. The search adds each unit that includes a file with a place of the name, and each unit says which places it binds to the referent and which it binds to another declaration. A place that is edited and that a unit binds to another declaration is a reason (`oxabl_daemon::rename::other_bindings`). An include that one unit expands more than once is a reason too: each expansion can bind the name differently, and one edit changes all of them. An include place that a unit of the search reports, and that a unit outside the search also includes, is a reason (`unreached_includers`): no search analysed that unit.
- **A fan-out.** A reason that many units give with the same words is one reason with the count of the units and the first three (`Gap::in_unit`, `other_bindings`).
- **A file that AppBuilder keeps.** A name in an `&ANALYZE-SUSPEND` block or a `&Scoped-define` list of a `.w` file has its own reason: AppBuilder rewrites those lists from its own tables.
- **A member that cannot be followed** (see also "Members of a class"). For a member: a supertype that did not resolve, a class whose member list is not complete, a declaration that oxabl cannot place, a method that `Progress.Lang.Object` declares (`ToString`), and a member declared in an include. A class file of the workspace that the pass could not analyse can hold a subtype, so the reason names one example. A class file that oxabl cannot read is skipped and named instead. A `.p` or `.w` file cannot declare a class, so it is no subtype gap. A public member rename still refuses an unreadable procedure, because the procedure can call the method. `[workspace.sources].exclude` removes generated `.cls` templates from workspace discovery, the pass, the subtype index and the class listing, so an unreadable template outside the source tree does not block a rename.
- **A workspace index that is not ready or is out of date.** Ask again.

A `FUNCTION ... FORWARD` prototype (and an `IN` or `MAP TO` prototype) of a function that the unit defines is renamed with it, also when the rename starts at the prototype.

## Calls and strings that name at run time

A call whose target the text does not write as a name, and a string that holds the name, do not stop a rename. A rename cannot prove what reads them, and they are a risk of the code that uses them. The rename goes through and warns. There is no setting and no flag.

### Calls with a computed name

`oxabl_index::calls::computed_calls` reads the tokens of each source file of the workspace, open buffers included. So a call in a branch that is not compiled counts, and so does one in an `EDITING:` block, and a comment does not. The warning counts the calls that can reach the kind of name that is renamed:

| Renamed | Calls that it warns of |
| --- | --- |
| A program | `RUN VALUE(...)` and `CREATE CALL` |
| A procedure | `RUN VALUE(...)`, `CREATE CALL`, and a computed name in an event statement or a callback |
| A function | `DYNAMIC-FUNCTION` and `CREATE CALL` |
| A member of a class | `DYNAMIC-INVOKE` or `DYNAMIC-PROPERTY` whose name is computed, `CREATE CALL`, a reflection method that reaches or lists members, `Subscribe` or `Unsubscribe` with a computed name, and a computed name in an event statement or a callback |
| A class or an interface | `DYNAMIC-NEW` and `GetClass`, and, when the class or a superclass has a public static member, `DYNAMIC-INVOKE` or `DYNAMIC-PROPERTY` whose first argument is computed |

A name in one string is not computed: the rules about strings judge it. A computed name in an event statement or a callback is `SUBSCRIBE ... TO VALUE(...)`, `RUN-PROCEDURE cProc` (it takes a character expression, and only a string says the name), `EVENT-PROCEDURE cProc IN h`, and `SET-CALLBACK`, `SET-CALLBACK-PROCEDURE`, `SET-READ-RESPONSE-PROCEDURE` and `SET-CONNECT-PROCEDURE` whose name argument is not one string. A class event's `Subscribe` and `Unsubscribe` take one or two arguments: a call `x:Subscribe(...)` with three or more is a method of another class. `GetClass` gives a class, so it is a call of no member.

### Strings

A string is warned of only when something can read the renamed name from it at run time. "Holds" means as a whole word. "Is" means that the whole string is the name, or one name of a list with commas and no space. A searched unit is a unit that the search of the rename analyses, with its includes.

| Renamed | A string can name it | What reads it | Where |
| --- | --- | --- | --- |
| A temp-table, a temp-table field, a buffer | when it holds the name | `BUFFER-FIELD`, `CREATE BUFFER`, a query string | the searched units |
| A database table or field | when it holds the name | the same | the searched units ("Database tables and fields") |
| A function | when it holds the name, or is the name | a query string, `DYNAMIC-FUNCTION`, a callback | holds: the searched units; is: each file |
| An internal procedure | when it is the name | `RUN VALUE`, `SUBSCRIBE`, `PUBLISH`, `RUN-PROCEDURE`, `SET-CALLBACK`, `EVENT-PROCEDURE`, an `INTERNAL-ENTRIES` list | each file |
| A method, property, event or data member | when it is the name | `DYNAMIC-INVOKE`, `DYNAMIC-PROPERTY`, a reflection method, `Subscribe` | the searched units; each file when a call of the workspace can read a member by a string |
| A class or an interface | when it is the full or the simple name, holds the full name of a class of a package, the path (`shop/order/Cart`, with either slash) or the file name (`Cart.cls`, `Cart.r`), or ends with `.Cart` after a preprocessor reference | `DYNAMIC-NEW`, `GetClass`, `DYNAMIC-INVOKE` of a static member | each file |
| A program | when it can mean the program ("What can mean the program") | `RUN VALUE`, a call object | each file |
| A variable, a parameter, a dataset, a data source, a query, a stream, a frame | never | nothing | no warning |

A rename of a routine or of a program also warns of a string that can mean the **new** name: a callback, an event or a `RUN VALUE` that has it would run the renamed code.

A string that the rename edits is not warned of. A string does not change another rule: a string in a branch of `&IF` that a searched unit does not compile now refuses a rename of a declared name or of a class, as any word there does. A string in the body of a preprocessor definition refuses too: in a searched unit for a declared name, and in each file for a class or a program.

Not seen: code that compares the `NAME` of a widget, a query or a dataset with a string.

### The warning

One warning holds the calls and the strings. It gives the two counts and the first ten places in the order of the files and lines, each with its file, line and what is there. `oxabl rename` prints it on stderr and exits 0. The language server applies the edit and shows it in one `window/showMessage` warning. `prepareRename` shows none. A rename of a database table or field reports its strings in its own way ("What is listed and not changed").

The rules `run-value`, `dynamic-invoke` and `computed-event-name` report the calls at their places. A string has no rule. The reference lens of a routine still says that such a call or string can reach it, because its count can be short.

## What a rename edits

The edit holds each file of the workspace that has a place, open buffers included. A buffer that is not on disk is no file of the workspace: when it writes the old name and the search lists no place in it, the rename refuses. For a table or a field, a short form of the name of three letters or more counts too. An open document is edited under the URI the client opened it with, also when that path goes through a link. A file that is open under two paths refuses the rename, because a client that shows the two as one would edit it twice. For a client that takes `documentChanges`, the edit of an open document names the version of its text, so an edit made in between makes the client refuse the whole rename. A file that is not open has no version. A client with no `documentChanges` gets `changes`. The rename of an include also sends a `window/showMessage` that names the include files.

`oxabl rename` reads the disk. An `oxabl.toml` that it cannot use stops it before the search: it prints the error, as `oxabl check` does, and exits 2. It writes the files only when each of them still holds the text that was analysed. It writes every new file, in its own encoding, next to its old one first. A failure there leaves every file as it was and removes the new files. Then it renames the new files one after another in a tight loop, and a rename that fails puts the files renamed before it back. A crash (a kill or a power loss) inside that loop is the one case that leaves some files renamed and some not. A crash before it leaves `.NAME.oxabl-PID.tmp` files and every real file whole. With `--check` it writes nothing and lists the files. The exit code is 0 for a rename, 1 for a refusal and 2 for a usage error or a failure.

## Tests

`crates/oxabl/tests/lsp_tests/rename_lsp.rs` runs `oxabl lsp` over stdio: a variable, a parameter, a buffer, a temp-table and a field, a function, a procedure across three files, a name in an include used by an unsaved buffer, a method with an override and an interface implementation, overloads, a property, class events (inherited, static, interface and abstract), `prepareRename`, the versions of `documentChanges`, and each refusal (new name, database name, collision in a scope, in an include and in a class hierarchy, a handle, a preprocessor name and substitution, a class, a shared variable, `Progress.Lang.Object`, a subclass that does not resolve, a new name that a field, a superclass member, an abbreviation or a program already has, a use in a branch that is not compiled, a preprocessor definition, a `LIKE`, an abbreviated field, an include that another unit binds to another declaration, a super procedure, a `RUN` of r-code that sets a handle, a temp-table that leaves the unit, a default label that a statement shows, and workspace files that can hide an includer with the first three named in the refusal and the full list in `window/logMessage`) and the renames that must go through (a `FORWARD` prototype, a name with a label of its own, a name with a place in an include when other workspace files have parse errors or unmodelled statements, and a rename past each kind of file that oxabl cannot read, which names the files in `window/logMessage` at each rename and in one `window/showMessage` warning for the connection; a method `unsubscribe` with three arguments and a `GetClass` call give a member rename no warning) and the warning of the calls with a computed name and of the strings, with a variable and a frame whose names are in a message text and give no warning. `crates/oxabl/tests/lsp_tests/schema_rename_lsp.rs` runs the rename of a table or a field through `oxabl lsp`: from the `.df` and from a use in code, in place and with a delta file, an abbreviated use, a use in an include, the listed dynamic uses and the control that lists none, `prepareRename`, and each reason above with a control that goes through. `crates/oxabl/tests/cli_tests/schema_rename_cli.rs` runs it through the command: the files written, the lines on stderr, `--check`, a refusal that writes nothing. `crates/oxabl/tests/cli_tests/rename_cli.rs` runs the command, and runs `oxabl check` before and after a rename: the findings are the same, with the new name. It also checks that a class rename edits every place that writes a type, that an `oxabl.toml` that cannot be used is printed, that a file that cannot be written leaves every file as it was, that a name with a place in an include renames past parse-recovered and unmodelled files, that a rename past files that oxabl cannot read prints them on stderr and exits 0, and that a refusal names the blocking files and prints the full list when more than three block it. `crates/oxabl_daemon/tests/integration/rename_index.rs` asks for a rename while a thread writes a file in a loop, and asks again until a write dates the index between a pass and its check, and wants that refusal. `crates/oxabl_index/tests/calls.rs` holds the facts of `DynamicCalls`. A test of a refusal gives its fields a `LABEL` and uses `MESSAGE`, so that no other reason hides a check that does not work; `refused_for` asserts that the message holds one reason.

## Known limits

- An enum is not renamed. A class is not moved to another package, and a program is not moved to another directory.
- The warning of computed calls is not narrowed by the literal parts of the expression or by the handle, so it counts calls that cannot reach the name. The warning of strings does not read what uses a string, so it counts a message text that holds the name of a field or is the name of a procedure.
- Oxabl finds the file of a class by its path. Where the file system tells case apart, a name of the class in another case than the path (`shop.CART` for `shop/Cart.cls`) resolves to nothing, and the rename refuses and names the place.
- A rename does not follow a super procedure. A routine that a program does not declare is refused.
- A program of the PROPATH that exists only as `.r` code is not seen. A `RUN-PROCEDURE "name"` with a string is a parse error of the parser today: the file counts as one with an incomplete dependency set, and the facts of its tokens are still read.
- The scans of text are blunt on purpose. A new name that a unit writes anywhere, an old name in a define body, and a field with a shorter start in the text are refused also when they mean nothing: the message names the reason, and the person chooses another name or edits the text.
- `ON` triggers, `DEFINE FRAME` and the other statements that the parser reads and does not model give a gap, and so a refusal.
- A member of a class in an include file is refused.
