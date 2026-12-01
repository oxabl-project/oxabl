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

Each reason is a line of the error message, and a test breaks if the check is removed.

- **The new name is not a name.** It must be one identifier that the lexer reads as one: it starts with a letter and has letters, digits and `# $ % & - _`. A reserved or unreserved keyword (`DEFINE`, `def`, `END`) is refused. It makes no difference if the name is spelled in upper case.
- **A gap of find references.** Every gap of the referent (`docs/design/references.md`, "An incomplete answer says so") is a reason, also a standing gap about files that could not be analysed. The one exception is the standing line about a handle that a file gets from elsewhere: it is replaced by the check below.
- **A call that can reach the name and that no search follows.**
  - `RUN VALUE(...)`, `DYNAMIC-FUNCTION`, `DYNAMIC-INVOKE`, `DYNAMIC-NEW`, `DYNAMIC-PROPERTY`, class reflection (`GetClass`, `GetMethod`, ...), a string `Subscribe`, and a file that oxabl cannot read, such as an encrypted file.
  - For a routine, a `RUN name IN handle` or a call of a super procedure where the file does not follow the handle, when it names the routine (`oxabl_index::calls::DynamicCalls::unfollowed_names`). A call that names another routine does not stop the rename.
- **A place that the file does not write as the name.** Each span that the search returns must hold the whole old name. A use that a `{&name}` substitution writes, an abbreviation of a field name, and text that a preprocessor name builds make the rename refuse.
- **A string that holds the name.** The compiler reads a string as a name in `BUFFER-FIELD("name")`, `RUN VALUE("name")` and a query string. A string literal of a searched unit that holds the old name as a whole word is a reason.
- **A name collision.** The new name is looked up from the innermost scope of each place in each unit that the search reads, in each namespace. A declared name there is a reason. This covers a name that an include brings into another unit, so an include that many units share is renamed only when the new name is free in all of them. A database table or a field with the new name is a reason too. For a member, a member of that name in any class of its hierarchy (and a built-in supertype that can declare it) is a reason. A respelling of the same name in another case is no collision.
- **A member that cannot be followed.** For a method or property: a supertype that did not resolve, a class whose member list is not complete, a declaration that oxabl cannot place, a member that `Progress.Lang.Object` declares (`ToString`), and a member declared in an include.
- **A workspace index that is not ready or is out of date.** Ask again.

## What a rename edits

The edit holds each file of the workspace that has a place, open buffers included. For a client that takes `documentChanges`, the edit of an open document names the version of its text, so an edit made in between makes the client refuse the whole rename. A file that is not open has no version. A client with no `documentChanges` gets `changes`. The rename of an include also sends a `window/showMessage` that names the include files.

`oxabl rename` reads the disk. It writes the files only when each of them still holds the text that was analysed, each through a temporary file and a rename in its own encoding. When a write fails, it puts back the files written before it. With `--check` it writes nothing and lists the files. The exit code is 0 for a rename, 1 for a refusal and 2 for a usage error or a failure.

## Tests

`crates/oxabl/tests/rename_lsp.rs` runs `oxabl lsp` over stdio: a variable, a parameter, a buffer, a temp-table and a field, a function, a procedure across three files, a name in an include used by an unsaved buffer, a method with an override and an interface implementation, overloads, a property, `prepareRename`, the versions of `documentChanges`, and each refusal (new name, database name, collision in a scope, in an include and in a class hierarchy, a dynamic call, `DYNAMIC-FUNCTION`, a handle, a string, a preprocessor name and substitution, a program, a class, a shared variable, an encrypted file, `Progress.Lang.Object`, a subclass that does not resolve). `crates/oxabl/tests/rename_cli.rs` runs the command, and runs `oxabl check` before and after a rename: the findings are the same, with the new name.

## Known limits

- A class and a file are not renamed.
- A rename does not follow a super procedure. A routine that a program does not declare is refused.
- `ON` triggers, `DEFINE FRAME` and the other statements that the parser reads and does not model give a gap, and so a refusal.
- A member of a class in an include file is refused.
