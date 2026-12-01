# Rename symbol

`oxabl lsp` answers `textDocument/prepareRename` and `textDocument/rename`. `oxabl rename FILE:LINE:COLUMN NEWNAME` makes the same edit from the command line and writes the files.

A rename edits each place that find references lists (`docs/design/references.md`). It is safe only when that list is complete. So a rename **fails closed**: when the list can be short, or the edit can change the meaning of the code, it makes no edit and the answer names each reason. It never renames a part of the uses.

The code is in `oxabl_pipeline::rename` (what one unit says), `oxabl_daemon::rename` (the search and the judgement), `oxabl_daemon::hierarchy::member_family` (overrides and implementations), `oxabl_lsp::rename` (the requests) and `crates/oxabl/src/rename_cmd.rs` (the command).

## What can be renamed

| The name is | Result |
| --- | --- |
| A variable, parameter, buffer, temp-table, temp-table field, dataset, data source, query, stream or frame | Renamed |
| An internal procedure or a user-defined function | Renamed in its program and in each program that runs it |
| A method or a property of a class | Renamed with the methods or properties of the same name that it overrides, implements, or that override or implement it, and each call |
| A name declared in an include file | Renamed in the include, and each unit that includes it changes with it. The server shows a message that names the include files |
| A database table or field | Refused: its name comes from the schema |
| A field that a temp-table copies with `LIKE` | Refused: it keeps the name of the database field |
| A program, a class, an interface or an enum | Refused: it needs a rename of the file and of each `USING` and qualified name. A rename of a file is not done |
| Anything else (a label, a preprocessor name, a keyword) | Refused |

The new name is kept as typed. `prepareRename` gives the range and the text of the name at the cursor.

## What makes a rename refuse

Each reason is a line of the error message, and a test breaks if the check is removed. A message lists at most 20 reasons.

- **The new name is not a name.** It must be one identifier that the lexer reads as one: it starts with a letter and has letters, digits and `# $ % & - _`. A reserved or unreserved keyword (`DEFINE`, `def`, `END`) is refused. It makes no difference if the name is spelled in upper case.
- **A gap of find references.** Every gap of the referent (`docs/design/references.md`, "An incomplete answer says so") is a reason, also a standing gap about files that could not be analysed. The one exception is the standing line about a handle that a file gets from elsewhere: it is replaced by the check below.
- **A call that can reach the name and that no search follows.**
  - `DYNAMIC-INVOKE`, `DYNAMIC-NEW`, `DYNAMIC-PROPERTY`, class reflection (`GetClass`, `GetMethod`, ...), a string `Subscribe`, and a file that oxabl cannot read, such as an encrypted file.
  - For a routine, a `RUN VALUE(...)` or `DYNAMIC-FUNCTION` blocks the rename only when it can reach the routine's program (`Referent::search`, `ReverseGraph::own_calls`). It reaches it when (a) the program has one itself, (b) any file has a `RUN VALUE(...) IN h`, a `DYNAMIC-FUNCTION(... IN h)` or a `CALL` object, and the program stays callable by its handle: some file runs it `PERSISTENT`, or it hands out `THIS-PROCEDURE`, or (c) the program can be a super procedure (the workspace has `ADD-SUPER-PROCEDURE`, and the program stays callable or adds itself) and any file has a `RUN VALUE` or `DYNAMIC-FUNCTION`. A `RUN VALUE(cProg)` of an external program in another unit blocks nothing.
  - For a routine, a `RUN name IN handle` or a call of a super procedure where the file does not follow the handle, when it names the routine (`oxabl_index::calls::DynamicCalls::unfollowed_names`). A call that names another routine does not stop the rename.
  - For a routine, a plain `RUN name` of any file that declares no such routine, when the workspace calls `ADD-SUPER-PROCEDURE`: a super procedure can supply the routine (`supplied_by_super`).
  - For a routine, a string of any file of the workspace that is the name, or one name of a list with commas and no space (`DynamicCalls::string_names`): `SUBSCRIBE`, `PUBLISH` and `RUN-PROCEDURE` strings, `SET-CALLBACK`, `SET-CALLBACK-PROCEDURE`, `EVENT-PROCEDURE`, `INTERNAL-ENTRIES` lists and any other string that a call reads as a routine name. Nothing fails at compile time when the routine is renamed.
  - For a routine, a `SUBSCRIBE` or `RUN-PROCEDURE` whose name is computed (`RUN-PROCEDURE cProc`: it takes a character expression, and only a string says the name) blocks the rename when it can reach the routine's program, as a `RUN VALUE` does.
  - An event statement that starts a block body (`DO:`, `FOR EACH ...:`, `PROCEDURE p:`) is read like any other. A colon that a space follows ends a block header; the colon of `h:Subscribe(` has none.
- **A place that the file does not write as the name.** Each span that the search returns must hold the whole old name. A use that a `{&name}` substitution writes, an abbreviation of a field name, and text that a preprocessor name builds make the rename refuse.
- **Text that can mean the old name and that the search does not read.** Each unit that the search reads is scanned for:
  - a string literal that holds the old name as a whole word (`BUFFER-FIELD("name")`, `RUN VALUE("name")`, a query string);
  - the old name as a word in a branch of `&IF` that the preprocessor does not compile now, in the unit or in an include (`ExpandedFile::skipped_text`): another set of values compiles it;
  - the old name as a word in the body of a `&GLOBAL-DEFINE`, `&SCOPED-DEFINE` or other directive of the unit or of an include it reads: a `{&define}` writes it where no rename can change it;
  - a `LIKE` that names the old name;
  - an include that a branch the preprocessor does not compile now includes: the include is found over the include paths and read for the old and the new name, and the includes it names in turn (at most 64 files, 4 deep). An include named by a preprocessor value, or one that is not found, is a reason;
  - for a field, an identifier that is a shorter start of the old name and that no declaration binds where it is written (`tt.custNa`, `custNa` in a `FOR EACH`, also as the first statement of a block). A word written with a qualifier counts whatever the qualifier is: the search does not resolve a field that is written as an abbreviation;
  - for a field, a `BUFFER-COPY` or `BUFFER-COMPARE`, as a statement or a method: they match fields by name;
  - for a temp-table, a buffer, a dataset or a field, a way to leave the unit: a `TABLE`, `TABLE-HANDLE`, `DATASET` or `DATASET-HANDLE` parameter, a `BUFFER` argument of a `RUN`, the `:HANDLE` of a temp-table, a buffer or a dataset (the handle of `THIS-PROCEDURE`, a frame or a widget is none), `WRITE-XML`, `WRITE-JSON`, `READ-XML`, `READ-JSON`, `:BUFFER-FIELD` or `:DEFAULT-BUFFER-HANDLE`. Other code then reads its names at run time. The scan does not follow the handle, so any such form in a unit that the search reads is a reason.
- **The default label.** A variable, a parameter or a temp-table field that has no `LABEL`, no `COLUMN-LABEL` and no `LIKE` takes its name as its label. The rename refuses when any unit shows the name in `DISPLAY`, `UPDATE`, `SET`, `PROMPT-FOR`, `ENABLE`, `INSERT`, `DEFINE FRAME`, `FORM` or `DEFINE BROWSE`, or reads `:LABEL` or `:COLUMN-LABEL`, and the reason names the file and the line. The statement is found by walking back to its start, however long it is. A place counts when the search found it, or when it is spelled like the name and no other declaration binds it there (a local variable of the same spelling in another procedure does not). For a field, the name of its table or of a buffer of it (`DISPLAY tt`) shows all its fields. A statement with `NO-LABELS` shows no label. A name with a label of its own, and a name that no statement shows, are renamed.
- **A name collision.** The new name is looked up from the innermost scope of each place in each unit that the search reads, in each namespace. A declared name there is a reason. This covers a name that an include brings into another unit, so an include that many units share is renamed only when the new name is free in all of them. A database table or a field with the new name is a reason too. For a member, a member of that name in any class of its hierarchy (and a built-in supertype that can declare it) is a reason. A respelling of the same name in another case is no collision.
- **A new name that the unit writes already.** The temp-table fields, the members of a superclass, the abbreviations of fields and the names of programs are not all in the scope tree. So a rename refuses when a searched unit writes the new name as an identifier, or in a branch that is not compiled. It also refuses a new name for a field that starts like another field of the same temp-table, or that another field starts like, and a new name for a routine that is the name of a program of the workspace.
- **An include that another unit binds to another declaration.** A place in an include is edited for each unit that includes it. The search adds each unit that includes a file with a place of the name, and each unit says which places it binds to the referent and which it binds to another declaration. A place that is edited and that a unit binds to another declaration is a reason (`oxabl_daemon::rename::other_bindings`). An include that one unit expands more than once is a reason too: each expansion can bind the name differently, and one edit changes all of them. An include place that a unit of the search reports, and that a unit outside the search also includes, is a reason (`unreached_includers`): no search analysed that unit.
- **A fan-out.** A reason that many units give with the same words is one reason with the count of the units and the first three (`Gap::in_unit`, `other_bindings`).
- **A file that AppBuilder keeps.** A name in an `&ANALYZE-SUSPEND` block or a `&Scoped-define` list of a `.w` file has its own reason: AppBuilder rewrites those lists from its own tables.
- **A member that cannot be followed.** For a method or property: a supertype that did not resolve, a class whose member list is not complete, a declaration that oxabl cannot place, a member that `Progress.Lang.Object` declares (`ToString`), and a member declared in an include.
- **A workspace index that is not ready or is out of date.** Ask again.

A `FUNCTION ... FORWARD` prototype (and an `IN` or `MAP TO` prototype) of a function that the unit defines is renamed with it, also when the rename starts at the prototype.

## What a rename edits

The edit holds each file of the workspace that has a place, open buffers included. For a client that takes `documentChanges`, the edit of an open document names the version of its text, so an edit made in between makes the client refuse the whole rename. A file that is not open has no version. A client with no `documentChanges` gets `changes`. The rename of an include also sends a `window/showMessage` that names the include files.

`oxabl rename` reads the disk. It writes the files only when each of them still holds the text that was analysed. It writes every new file, in its own encoding, next to its old one first. A failure there leaves every file as it was and removes the new files. Then it renames the new files one after another in a tight loop, and a rename that fails puts the files renamed before it back. A crash (a kill or a power loss) inside that loop is the one case that leaves some files renamed and some not. A crash before it leaves `.NAME.oxabl-PID.tmp` files and every real file whole. With `--check` it writes nothing and lists the files. The exit code is 0 for a rename, 1 for a refusal and 2 for a usage error or a failure.

## Tests

`crates/oxabl/tests/rename_lsp.rs` runs `oxabl lsp` over stdio: a variable, a parameter, a buffer, a temp-table and a field, a function, a procedure across three files, a name in an include used by an unsaved buffer, a method with an override and an interface implementation, overloads, a property, `prepareRename`, the versions of `documentChanges`, and each refusal (new name, database name, collision in a scope, in an include and in a class hierarchy, a dynamic call, `DYNAMIC-FUNCTION`, a handle, a string, a preprocessor name and substitution, a program, a class, a shared variable, an encrypted file, `Progress.Lang.Object`, a subclass that does not resolve, a new name that a field, a superclass member, an abbreviation or a program already has, a use in a branch that is not compiled, a preprocessor definition, a `LIKE`, an abbreviated field, an include that another unit binds to another declaration, a super procedure, an event string, a temp-table that leaves the unit, and a default label that a statement shows) and the renames that must go through (a `FORWARD` prototype, a name with a label of its own). `crates/oxabl/tests/rename_cli.rs` runs the command, and runs `oxabl check` before and after a rename: the findings are the same, with the new name. It also checks that a file that cannot be written leaves every file as it was. `crates/oxabl_daemon/tests/integration/rename_index.rs` asks for a rename while a thread writes a file in a loop, and asks again until a write dates the index between a pass and its check, and wants that refusal. `crates/oxabl_index/tests/calls.rs` holds the facts of `DynamicCalls`. A test of a refusal gives its fields a `LABEL` and uses `MESSAGE`, so that no other reason hides a check that does not work; `refused_for` asserts that the message holds one reason.

## Known limits

- A class and a file are not renamed. The rename of a class with its file, its `USING` and each qualified name is a later change.
- A rename does not follow a super procedure. A routine that a program does not declare is refused.
- A program of the PROPATH that exists only as `.r` code is not seen. A `RUN-PROCEDURE "name"` with a string is a parse error of the parser today: the file counts as one with an incomplete dependency set, and the facts of its tokens are still read.
- The scans of text are blunt on purpose. A new name that a unit writes anywhere, an old name in a define body, and a field with a shorter start in the text are refused also when they mean nothing: the message names the reason, and the person chooses another name or edits the text.
- `ON` triggers, `DEFINE FRAME` and the other statements that the parser reads and does not model give a gap, and so a refusal.
- A member of a class in an include file is refused.
