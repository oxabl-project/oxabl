# oxabl for VS Code

ABL support for VS Code, from [oxabl](https://github.com/oxabl-project/oxabl).
It covers Progress ABL files (`.p`, `.w`, `.cls`, `.i`, `.v`).

## Getting started

1. Install the extension (see [Install](#install)). It updates itself.
2. Open the folder that holds your `oxabl.toml`: the root of the ABL sources.
   Without one, you get highlighting only. The
   [build wrapper guide](https://github.com/oxabl-project/oxabl/blob/master/docs/build-wrapper.md)
   explains the settings.
3. Click **Install** when the extension offers the oxabl CLI. It updates
   itself too.
4. Trust the folder. A build runs the worker command of `oxabl.toml`, so
   nothing builds in a folder you did not trust.
5. Wait for the first build. With an empty cache it compiles every unit, which
   can take minutes. After that, a save compiles only what it changed.
6. Nothing to add to `.gitignore` for the default output: the CLI writes a
   `.gitignore` into `.oxabl/`. Add an output directory that is not below
   `.oxabl/` (for example `build`) to your ignore file yourself. An older CLI
   also needs `.oxabl/` there.

## Install

The extension is not on the Marketplace. Install it from a GitHub release:

1. Open the newest release whose tag starts with `oxabl_vscode-v` on the
   [releases page](https://github.com/oxabl-project/oxabl/releases).
2. Download the VSIX of your platform. It carries the `oxabl` CLI, so you
   need no second install:
   - Linux x86_64: `oxabl-vscode-<version>-linux-x64.vsix`
   - Alpine Linux x86_64 (for example an Alpine container): `oxabl-vscode-<version>-alpine-x64.vsix`
   - Windows x86_64: `oxabl-vscode-<version>-win32-x64.vsix`
   - Any other platform: `oxabl-vscode-<version>.vsix`. It has no binary; see
     [Install the oxabl CLI](#install-the-oxabl-cli).

   A release that is older than the platform VSIXs has only the universal VSIX.
3. Run `code --install-extension oxabl-vscode-<version>.vsix`. Or open the
   Extensions view, choose `…` and **Install from VSIX…**.

In a WSL window, the extension runs in WSL, so install it there: run the
`code` command in the WSL terminal, or use **Install from VSIX…** while the
WSL window is open. See [Windows and WSL](#windows-and-wsl).

After this, the extension updates itself.

The extension needs VS Code 1.95 or newer.

## Several folders in one window

A window with two or more workspace folders starts one language server for
each folder. Each server reads the `oxabl.toml` of its own folder, so the
include paths and the schema of one folder never leak into another.

- A folder that lies inside another folder of the window has no server of its
  own. The outer folder serves its files.
- A server starts the first time you open an ABL file of its folder. A folder
  whose files you never open costs no server. Opening a folder in the **ABL
  Schema** view also starts its server.
- A file outside every workspace folder has no language server in such a
  window. The `oxabl` output channel names each of these files once. Highlighting
  still works. Go to definition from a folder into such a file works.
- Removing a folder from the window stops its server.

A window with one folder, or none, has one server for all ABL files, started
when the extension activates.

## What works without the oxabl binary

Install the extension and open an ABL file. These features need nothing else:

- **Syntax highlighting.** A TextMate grammar colours ABL code. It also
  colours `abl` code blocks in Markdown files.
- **Editing.** Word selection knows ABL names such as `my-var-name` and
  `&SCOPED-DEFINE`. Lines indent after `DO:` and similar blocks, and fold on
  `&ANALYZE-SUSPEND` sections and `// #region` comments.
- **Snippets.** Type a prefix and choose the snippet from the suggestions:
  `find` (`FIND FIRST` and an `IF AVAILABLE` test), `foreach`, `defvar`,
  `deftt`, `proc`, `function`, `method`, `class` and `trycatch`. Tab moves
  between the placeholders. The snippets write keywords in the case of
  `keyword_case` in `[workspace.style]` of the nearest `oxabl.toml`. Upper case
  is the default, also for `Preserve`. The placeholders hold sample names, not
  names from your schema. When the language server runs, it serves the
  snippets in its own completion list (below).

## What needs the oxabl language server

The extension starts `oxabl lsp` when it finds the `oxabl` executable. Then
you also get, with no setup:

- **Code completion.** The suggestions at a statement start hold the
  statements that are valid in the scope at the cursor (no `METHOD` in a
  procedure file, no `PROCEDURE` in a method), the words after `DEFINE`, and
  the snippets where their body is valid. The names in scope come too: the
  variables, parameters, buffers and functions that are defined before the
  cursor, the members of the class and the members it inherits from classes of
  the workspace, and the built-in functions, with the type that fits an
  assignment first. After `obj:`, `THIS-OBJECT:`, `SUPER:`, `NEW Cls():`,
  `CAST(x, Cls):`, a class name or a chain (`obj:Child:`) come the members that
  the receiver reaches: the public ones, and the private and protected ones of
  the class you are in; a class name gives only the `STATIC` ones. A variable
  of a built-in class (`AS Progress.Lang.AppError`, also the variable of a
  `CATCH e AS Progress.Lang.Error` block) gives the members of that class. After a system handle (`SESSION:`), `BUFFER Customer:` or a variable
  `AS HANDLE` come the attributes and methods of the handle type, with the
  data type and a `read-only` mark; the type of a variable comes from the
  statements that store into it (`CREATE QUERY h`, `h = BUFFER b:HANDLE`), and
  a handle whose type oxabl cannot see gives the attributes and methods of
  every handle type. After `AS`,
  `NEW`, `INHERITS`, `IMPLEMENTS`, `CAST(x,`, `CATCH e AS` and `USING` come the
  data types and the classes, interfaces and enums of the include path and
  the documented built-in classes; a type
  of a package the file does not import is written with its simple name and
  adds the `USING` line. After `FIND FIRST` or `FOR EACH` come the
  buffers, temp-tables and tables of the schema; after `Customer.` its fields;
  in a `WHERE` the fields of the statement's records first. After `RUN` come
  the internal procedures and the programs on the include path, after `{` the
  include files, and after `{&` the preprocessor names. The `find` and
  `foreach` snippets offer the tables as a choice when the schema has at most
  30. A list that opens after `.`, `:`, `{`, `&` or `/` has no row
  selected, so Enter after `DISPLAY Customer.` writes a new line (the
  extension sets `editor.suggest.selectionMode` to `whenQuickSuggestion` for
  ABL files). Keywords are written in the case of
  `keyword_case`; with `Preserve` or no setting, in the case of the word you
  type, else of the nearest keyword before it. Where oxabl does not know what
  the cursor needs (in a comment or a string, after a statement end), the
  server gives no list, and VS Code shows the words of the open files. See
  [completion.md](https://github.com/oxabl-project/oxabl/blob/master/docs/design/completion.md).
  Choosing a procedure, a function, a method, a constructor after `NEW`, or a
  program writes the call with one placeholder for each parameter, named after
  it, with its mode when it is not `INPUT`: `RUN DoWork (piCount, OUTPUT
  pcName).`. Tab moves to the next one, and signature help opens. A parameter
  include (`{params.i}`) is one placeholder. A program, a method of another
  class file and a constructor get their arguments a moment after the insert,
  because the server reads their file then. A routine whose parameters oxabl
  does not know writes its name only, and one with several declarations (`DATE`,
  an overloaded method or constructor) writes its parentheses. `oxabl.completion.callArguments` sets this
  to `parentheses` or `none`. See
  [call-fill.md](https://github.com/oxabl-project/oxabl/blob/master/docs/design/call-fill.md).
- **Document outline.** The Outline view, the breadcrumbs, "Go to Symbol in
  File" (`Ctrl+Shift+O`) and sticky scroll show the declarations of the file:
  classes and their members, procedures, functions, temp-tables with their
  fields, variables, buffers and `ON` triggers. The declarations of an include
  file show under the `{file.i}` reference that brings them in; an include that
  oxabl cannot expand shows with a marker (`not found`, `cannot be read`,
  `not compiled`, ...). The editor places a declaration of an include at the
  reference, so choose it, then run Go to Definition (F12) in the editor to
  open the include file. The setting
  `oxabl.outline.includes` turns this off. The rest of the outline reads the
  file as written.
- **Syntax folding and selection.** Fold blocks, routines, definitions, long
  statements, comments, preprocessor branches, and the `&ANALYZE-SUSPEND` and
  `// #region` markers. **Fold All Block Comments** and **Fold All Regions**
  work. Use **Expand Selection** (`Shift+Alt+Right`) to grow from a token to
  its expression, statement, block, routine, and file. Both features read the
  file as written, so text from an include file does not fold. Wrong
  indentation does not change their ranges.
- **Go to Symbol in Workspace** (`Ctrl+T`). Finds classes, interfaces,
  procedures, functions, shared variables and files in every ABL file of the
  workspace, also files that are not open, and opens the declaration. An open
  file counts with its unsaved text. The first search reads the whole
  workspace, so it can take a moment in a large one. A search shows at most 256
  symbols, so type more of the name to narrow it. A declaration inside an
  include file does not show.
- **Go to Definition** (`F12`). Goes from a name to its declaration: a
  variable, parameter, buffer, temp-table and its fields, internal procedure,
  function or method, also when it is declared in an include file. `RUN x.p`
  and `RUN x` open the program, `{x.i}` opens the include, and a class name
  (`NEW`, `USING`, `INHERITS`, `IMPLEMENTS`, `AS CLASS`) opens its `.cls`. An
  inherited method goes to the class that declares it, each overload. A table
  and `table.field` go to the `.df`. A name that two files on the include path
  supply shows both. A name that does not resolve, or that is computed at run
  time (`RUN VALUE(...)`), goes nowhere.
- **Find All References** (`Shift+Alt+F12`, or `Shift+F12` to peek). Lists
  each use of the name at the cursor, with the same resolution as Go to
  Definition. A local name is searched in its file and in the includes the
  file uses. A program, an internal procedure, a function, a class or a
  method is also searched in the other files that can name it, also files
  that are not open: the files that `RUN` the program, and the files that name
  the class, a database field in the files that read its table, and a name
  declared in an include in each file that includes it. When the list can be
  short because of this name, a warning says why: for example a call through a
  handle that oxabl cannot follow, a shared variable, no include path, or a
  workspace index that is not ready. A reason that holds for the whole
  workspace and leaves out only a part of the search (a file that oxabl could
  not analyse) is written once to the `oxabl language server` output instead.
- **Reference-count code lenses.** Set `oxabl.referenceLenses.enable` to
  `true` to show a lens above each procedure, function, method, class,
  interface and property, with the number of places that use it
  (`3 references`), and above a program, with the number of files that run it
  (`3 references · used by 2 files`). A click lists the places that the lens
  counts. The count is the length of Find All References without the
  declaration. The count is made when a lens of the file comes into view: one
  search then counts every lens of the file, so a file with many declarations
  costs about one search. A count that can be short says so
  (`12+ references · incomplete: <reason>`). A procedure or function always says
  that calls through a handle are not followed, because a super procedure, a
  `PUBLISH`, a trigger or a callback can run it with no trace that oxabl
  follows. A method that overrides or implements another says that calls
  through a supertype are not counted. A program, class or member says it when a
  `RUN VALUE`, `CREATE CALL`, `DYNAMIC-NEW`, `DYNAMIC-INVOKE`,
  `DYNAMIC-PROPERTY`, a class event `Subscribe` with a method name as a string, or a class reflection call of the workspace can reach it,
  or when a file of the workspace cannot be read. Without such a call the count is exact, but it does not count a caller
  from outside the workspace (an AppServer client, a `-p` program). The lenses ask
  again after a save, a change on disk and an edit of another file. A declaration that oxabl does
  not resolve shows `references not known`, never a number. These lenses are
  off by default, and apart from the database effect lenses, which follow the
  rules in `oxabl.toml`. VS Code's `editor.codeLens` turns off both. See
  `docs/design/reference-lenses.md` in the repository.
- **Call hierarchy** (`Shift+Alt+H`). Shows the callers of a procedure,
  function, method or program, and the `RUN`, function and method calls it
  makes. On a name that is no routine, or on a keyword, it shows the routine
  that holds the cursor, or else the program. A call whose target is known only
  at run time (`RUN VALUE(...)`, `DYNAMIC-FUNCTION`, `PUBLISH`, a handle oxabl
  cannot follow) shows as a call with no icon and the detail
  `unresolved: ...`. When the list can be short, its first entry is
  `incomplete`, with the reason.
- **Go to Implementation** (`Ctrl+F12`). On an interface, a class, an abstract
  method or a method, lists the classes that implement or extend it, through
  any number of levels and in files that are not open. A method counts only
  with the same parameters: an overload is another method. When the list can be
  short, a warning says why: for example a class whose parent oxabl cannot
  resolve, a class file it cannot read, no include path, or a workspace index
  that is not ready.
- **Go to Super Method** (**oxabl: Go to Super Method** in the Command Palette
  and the editor menu). On a method, goes to the method it overrides or
  implements in the nearest supertype, or lists several in a peek view. An
  empty answer with a reason (a parent that oxabl cannot resolve, a method of
  `Progress.Lang.Object`) says that oxabl does not know, not that nothing is
  overridden. A method that overrides a class method and implements an
  interface method goes to both. On a name that is no method that oxabl reads,
  the command says so.
- **Type hierarchy** (**Peek Type Hierarchy** in the Command Palette and the
  editor menu). Shows the supertypes and the subtypes of a class, interface or
  enum, one level at a time. A supertype that oxabl cannot
  resolve is an item with no icon and the detail `unresolved: ...`, and a
  built-in type shows by name with no file. When the list can be short, its
  first entry is `incomplete`, with the reason. The first request reads the
  class files. After it, the daemon reads them again in the background after
  each change, so the next request finds the subtypes ready. A request that has
  to wait shows progress (the number of class files read) when it waits more
  than a moment.
- **Hover.** Point at a name to see what it is: a variable, parameter or
  property with its type, `EXTENT`, `INITIAL` and `NO-UNDO`; the signature of
  an internal procedure, function or method (each overload of an inherited
  method); a class header; a table or field from the schema with its format,
  label and the indexes it takes part in; a temp-table with its fields and
  indexes, including those it takes with `LIKE` (and a note when the source is
  not in the loaded schema). A built-in function, a statement
  keyword and a system handle show their name and a link to the Progress
  documentation. A name declared in an include file works. A name that does
  not resolve, or that two files supply, shows nothing. A procedure, function,
  method or `RUN` target also shows the tables it reads, creates, updates and
  deletes, with the lock of each read, directly and through the routines it
  calls. When a call cannot be followed (`RUN VALUE(...)`, a program that no
  file supplies, `RUN ... ON SERVER`), or when another body may run (a method
  that a subclass can override, an interface method, `PROCEDURE p IN SUPER`),
  the hover says that the list is incomplete. While a file it reads has unsaved
  changes, the hover shows no effects; save the file to see them.
- **Highlight other uses.** With the cursor on a name, the editor marks the
  other uses of it in the file. A use that changes the value (an assignment, an
  `OUTPUT` argument, the declaration) has the write colour, and every other use
  has the read colour. A buffer, a field, a procedure, a function, a method and a
  class name work as well as a variable. It uses the same resolution as **Go to
  Definition**, so a name that does not resolve has no mark of oxabl (VS Code
  can still mark the same word as text). In an include file, the marks are the
  uses in that file. A name that a macro or an include argument writes is not
  marked.
- **Document links.** Include references, `RUN` targets and `USING` names are
  links to the file each names (`Ctrl+Click`). A name that resolves to no file,
  or to more than one, is not a link.

  Local names need no setup. Programs, includes and classes are found through
  `include_paths` under `[workspace.sources]` in `oxabl.toml`, and tables and
  fields through `[workspace.schema]`. Text in an `&IF` branch that is not
  compiled has no definition, no hover and no link.

A folder with an `oxabl.toml` is a project. A project also gets:

- **Format on save.** The formatter changes ABL files only. It leaves a file
  that it cannot format safely byte for byte unchanged.
- **Format Selection.** Select text and run **Format Selection**. The
  statements that the selection touches get the layout that the whole file
  gives them, and no other line changes. A selection that starts or ends inside
  a statement takes the whole statement. When the file does not format, or the
  selection holds no statement, nothing changes and the `oxabl` output channel
  says why. This also applies to format on paste. The later lines of a comment
  that follows code on a line keep their indentation, unless the selection
  includes the block around it. Format on type is not
  offered.
- **Quick fixes.** A finding that has a fix shows a light bulb. **Quick Fix...** (Ctrl+.) offers it: **Add NO-UNDO** on a definition that lacks it. The fix is a few tokens next to the finding, written in the `keyword_case` of the project. It is never offered in an include file, in a file with a parse error, for text that an include or a preprocessor name writes, or in a program that another program includes (the server knows this after a workspace pass). The fix is for the text that the finding came from: when you type, the light bulb waits for the new findings. `diagnostics = false` turns it off. `oxabl check --fix` writes the same fixes to files.
- **Source actions.** Run **Source Action...** in the editor menu, with the
  whole file or a selection: **Fix keyword case** writes the keywords in the
  `keyword_case` of `[workspace.style]` (nothing to do under `Preserve`, the
  default), and **Expand keyword abbreviations** writes `DEF VAR` as
  `DEFINE VARIABLE`, `INT` as `INTEGER` and so on, in the same case. Only
  keywords change: never an identifier, a string, a comment, the text of a
  preprocessor line or an include, a word of a file name (`RUN src/init.p`), a
  class name (`NEW Log()`, `AS Int` in a file with `USING`), and not an
  abbreviation that the file also uses as a name (a variable `term`, a call
  `LOG(x)`), a member after `:` (`o:Init()`), or a word that the file declares
  as a name (a variable `procedure`, at every use). A file that does not parse
  has no source action, and a client that takes no code action literal gets
  none. To apply them on save, add their kinds:

  ```json
  "editor.codeActionsOnSave": {
    "source.fixKeywordCase.oxabl": "explicit",
    "source.expandAbbreviations.oxabl": "explicit"
  }
  ```

  **Organize USINGs** (`source.organizeImports`, also the editor's
  "Organize Imports" command) sorts the `USING` statements, removes those that
  nothing uses and adds those that a `NEW` needs and one class resolves. It
  keeps a `USING` that a string, `DYNAMIC-NEW`, `DYNAMIC-CAST`, `Class:GetClass`,
  an include that did not resolve or a macro may need, and the action title
  says why. It never changes the order of wildcards, because the compiler takes
  the first import that gives a name.
  **Strip AppBuilder markup** (`source.stripAppBuilder.oxabl`) removes the
  `&ANALYZE-SUSPEND` and `&ANALYZE-RESUME` lines and the other AppBuilder
  markers of a file that has them, and keeps all code. The file no longer opens
  in the AppBuilder after it.

  The extension needs no other setting. `oxabl fix --keyword-case`,
  `oxabl fix --expand-abbreviations`, `oxabl fix --organize-usings` and
  `oxabl fix --strip-appbuilder` make the same edits in CI.
- **Live diagnostics.** Lint and semantic diagnostics show in the Problems
  panel. The rule severities come from `oxabl.toml`. An edit to `oxabl.toml`
  applies at once, with no reload. A finding of the `strict.handles` and
  `strict.nulls` rules lists the statements on its path under it, such as
  the `FIND ... NO-ERROR` that may leave a buffer empty or the create of a
  handle that leaks. Click one to go to it, also in an include file.
- **Include context.** An include file (`.i`) has no meaning alone: a
  variable it declares is used or unused only in a file that includes it. An
  open include starts in fragment mode, and the status bar says
  `oxabl: fragment`. Click it, or run **oxabl: Select Include Context**, to
  pick a root file that includes it, directly or through another include.
  Then the diagnostics of the include are the findings of that root with the
  include expanded in it, unsaved edits included, and the status bar says
  `oxabl: in <root>`. The list needs include paths under `[workspace.sources]`
  in `oxabl.toml`, and says so when there are none. The choice lasts until you
  close the file or the language server restarts.
- **Inactive branches.** The `&IF`, `&ELSEIF` and `&ELSE` branches that the
  preprocessor does not compile are dimmed. The colours of the text stay. The
  compile environment comes from `[workspace.preprocessor]` in `oxabl.toml`
  (for example `opsys` and `proversion`). In an include, the selected include
  context decides. In fragment mode, a condition on a name that the includer
  can set is not decided. A branch whose condition oxabl cannot decide is never
  dimmed: a function that it does not model (such as `SEARCH`), `PROVERSION`
  with no `proversion` set, a name that an include it cannot read can define,
  or `OPSYS`, `WINDOW-SYSTEM`, `BATCH-MODE` or `PROCESS-ARCHITECTURE` when
  `oxabl.toml` does not set `opsys`, `window-system`, `batch-mode` or
  `process-architecture`, or `DBTYPE` of a database that `database-types` does
  not name. Their defaults do not dim anything. An include gets no dimming when
  a root that includes it has an include that oxabl cannot find. While you
  type plain text, the dimming stays; an edit of a directive line, a removal, a
  paste with `&`, `{`, a comment or a quote, or text inside a multi-line `&IF`
  condition or a definition that continues after `~` removes it until oxabl
  has read the new text. Set `oxabl.inactiveRegions.enable` to `false` to turn the
  dimming off.
- **Expanded compilation unit.** **oxabl: Show Expanded Compilation Unit**
  opens a read-only view beside the file: the source oxabl parsed after
  preprocessing. For an include it uses the selected include context, or the
  include alone in fragment mode. Each include sits between a `▼` line and a
  `▲` line and starts folded; unfold each one on its own. The `▼` line links to
  the include file and to each `{...}` that brought it in. **Go to Definition**
  (`F12`) on any line opens the line that wrote it. The findings of the same
  analysis show in the view and point to the file that holds them. Unsaved
  edits of the file and of its includes, and a change of `oxabl.toml`, refresh
  the view. The top of the view says when the expansion is reduced (an include
  that was not found, a cyclic include, the depth limit) or failed.

- **Compile views and check syntax.** These commands compile the active ABL
  file on the AVM worker that `[build.workers]` of `oxabl.toml` starts, with no
  r-code: **oxabl: Show Compiler Listing**, **Show Debug Listing**, **Show
  XREF (Text)**, **Show XREF (XML)** and **Show Preprocessed Source** open the result in
  a read-only editor beside the file. In an XREF, each line that names a source
  line is a link to it. **oxabl: Check Syntax with the Compiler** shows the
  messages of the compiler in the Problems panel, from the source
  `oxabl-compiler`, next to the diagnostics of oxabl. The compiler reads the
  text of the editor, so an unsaved edit counts, and a message in an include
  file is placed in the include file. The commands need a trusted workspace and
  a worker command in `oxabl.toml`. See `docs/design/compile-views.md`.

- **Semantic highlighting.** The server colours a name by what it is: a
  variable, a parameter, a property, a procedure or function, a method, a
  class, an interface, an event, a database table, a database field, a
  temp-table, a temp-table field, a buffer or a dataset. A token is given only
  for a name that oxabl resolves to one thing. Text that it does not resolve (a
  name it cannot find, a keyword, a string, a comment) keeps the colour of the
  grammar, and so do the whole file and every name when no server runs or the
  theme has semantic highlighting off. A declaration has the modifier
  `declaration`, and a `STATIC` member of a class has `static`. The types that
  VS Code does not know (`table`, `tempTable`, `buffer`, `dataset`,
  `databaseField`, `tempTableField`) style like `type`, `variable` and
  `property` until a theme styles them. To change a colour, add a rule to
  `editor.semanticTokenColorCustomizations`, for example
  `{"rules": {"databaseField": "#4ec9b0", "tempTableField:declaration": {"bold": true}}}`.
  Set `oxabl.semanticTokens.enable` to `false` to turn the server's tokens off,
  or `editor.semanticHighlighting.enabled` to `false` for every extension.
  Preprocessor names (`{&name}`) are not tokens yet. See
  `docs/design/semantic-tokens.md` in the repository.
- **Diff views.** The two sides of a Git diff get the same highlighting. The
  old side is a read-only `git:` document (a `gitlens:` document too), and the
  server gives it the same semantic tokens as the file, from its own text: the
  includes, the schema and the `oxabl.toml` are those of the workspace folder
  of the file, and the file need not exist now. The old side also has document
  links, an outline and folds. It has no diagnostics (it adds nothing to the
  Problems panel), no code action, no formatting, and no hover, completion or
  go to definition yet. A document of a file outside every workspace folder
  keeps the colours of the grammar. The server serves at most 32 such
  documents at once; older ones go back to the grammar. See
  `docs/design/read-only-documents.md`.
- **Database inlay hints.** Short labels in the code show the database facts
  that ABL does not show. `index <name>` after a search (with `WHOLE-INDEX` when
  no condition brackets the index) shows in every project, with no strict rule.
  A project whose `oxabl.toml` enables a rule of `strict.locks`,
  `strict.transactions` or `strict.access` (for example
  `enable = ["strict.locks"]` under `[workspace.lint]`) also gets `SHARE-LOCK`
  after a read that names no lock, and `transaction starts` / `transaction ends`
  and `<buffer> scope starts` / `<buffer> scope ends` around a transaction or a
  buffer scope that the compiler makes wider than the code shows. Hover a hint
  to see why and which rule reports it (the index hint has no rule). Each of
  these kinds shows only where
  its rule is on: lock hints need `default-lock` (LK001), scope hints
  `scope-widened` (TX005), transaction hints `implicit-transaction` (TX001) or
  `procedure-wide-transaction` (TX002). In an include, the hints come from the
  selected include context; without one, a hint that depends on the including
  file is left out, and the others say that an includer can change them. A
  fact that oxabl does not know gives no hint, for example in a file with an
  include that was not found (for the index hint, a read after that include),
  or a table that the schema does not have. Turn
  each kind off with the `oxabl.inlayHints.*` settings, or all hints with VS
  Code's `editor.inlayHints.enabled`. The hints need the schema under
  `[workspace.schema]`. The index hint costs one analysis of the file for each
  version of its text, also in a project with no strict rule.
- **Signature help and parameter-name hints.** Inside the parentheses of a
  call, VS Code shows the parameters of the routine the call reaches and
  marks the argument at the cursor. It works for a user function, a method of
  a class of the workspace (through the type of the receiver), a constructor
  (`NEW`, `SUPER(`, `THIS-OBJECT(`), a `RUN` of an internal or external
  procedure, and the common built-in functions. A method with overloads shows
  all of them, and the one that the arguments pick comes first; when the
  arguments pick none, no overload is marked. A call that oxabl cannot
  resolve shows no signature, and the methods of a built-in class show none
  yet. The same calls get the name of the parameter as an inlay hint before
  each argument (`OUTPUT` or `INPUT-OUTPUT` as well, when the parameter has
  that mode and the call does not write it). The hints are off until you
  turn on `oxabl.inlayHints.parameters`. A call gets hints only when exactly
  one declaration is known, and an argument that already says the name of its
  parameter gets none (the same name, `cName` for `pcName`, or a name that is
  the end of the other). A parameter list that starts with an include
  (`SetData({inc/std-params.i}, INPUT pcDocNum AS CHARACTER)`) shows the
  include as one entry with the count of its parameters, `{inc/std-params.i}
  (2 parameters)`, in the signature and in the hover. The arguments for the
  include get one hint, on the first of them, that names the include. A
  declaration whose include holds a `{&name}` reference or an `&IF`, or did
  not arrive, shows no signature, and the other methods of its class keep
  theirs. Its hover shows the include with no count. After you edit a
  function in one file, the hints of a call in another open file can show the
  old parameter names until that file changes again. The signature help
  follows VS Code's `editor.parameterHints.enabled`.
- **ABL Schema view.** The Explorer has an **ABL Schema** view of the `.df`
  files that `[workspace.schema]` in `oxabl.toml` names, with no database
  connection: each file is a database, with its tables, their fields and
  indexes, and its sequences. The filter button (or **oxabl: Filter Schema**)
  keeps the tables and fields whose name, label or description holds the text,
  and a table also by its dump name; it ignores case. Click a field, index or
  sequence to open the `.df` at its `ADD` line. The context menu has **Open in
  .df**, **Copy Name** and **Copy table.field**. The icon on a table opens a
  page with its fields and indexes. The view follows changes of the `.df`
  files and of `oxabl.toml`, also outside the workspace folder. With no
  schema configured, the view says why. A warning above the tree names a
  schema directory without a `.df`, and a database with problems (an
  `UPDATE`, `DROP` or `RENAME` that oxabl does not apply, a field of an
  unknown table) shows them at its top.

Without an `oxabl.toml`, the language server does not format and does not
report diagnostics, and it shows no message about it. Add an `oxabl.toml` to
turn them on.

It looks for the `oxabl` binary in this order: the `oxabl.server.path` setting,
then the CLI that the extension installed (the install record names it), when
its version is the same as the bundled binary or newer, then the binary bundled
in a platform-specific VSIX (`server/oxabl` in the extension folder,
`server/oxabl.exe` on Windows), then `~/.local/bin/oxabl` (on Windows
`%LOCALAPPDATA%\oxabl\bin\oxabl.exe`; the directory in `OXABL_INSTALL_DIR`
when that is set), then your `PATH`. The last two apply only when the bundled
binary cannot run. The bundled binary is a minimum: the editor never runs an
older oxabl than the one in its extension, unless you set `oxabl.server.path`.
The universal VSIX has no bundled binary and starts at `~/.local/bin/oxabl`.
The `oxabl` output channel names the binary that the editor runs, its version
and the reason. To get the binary, see
[Install the oxabl CLI](#install-the-oxabl-cli). The `oxabl` output channel
(**Output** panel) says when the binary was not found. Install the binary later,
then run **oxabl: Restart Server**.

The language server uses a shared oxabl daemon for each workspace. On a busy
machine the daemon can take some seconds to start. The language server then
waits for it, for 60 seconds at most, and the status bar shows that it starts.
The `oxabl` output channel shows a line for a start that takes more than one
second. After 60 seconds the language server stops and the output channel names
the daemon that did not start. That daemon stays; stop it with the `kill`
command in the message if it is stuck.

In a project, these features follow `[workspace.features]` in `oxabl.toml`:
`diagnostics = false` stops the diagnostics, the dimming of inactive branches, the database effect lenses and every inlay hint (the parameter names too). Completion, hover, navigation, signature help, the outline and the reference-count lenses do not need diagnostics. `format = false` stops formatting, so format on save, Format Selection and the source actions do
nothing. An `oxabl.toml` that oxabl cannot read turns both off until you fix
it.

`oxabl.enable: false` stops the server on one machine, also when the binary
is installed.

## Install the oxabl CLI

When no `oxabl` binary is found, the extension asks when it starts, that is
when you open an ABL file: "The oxabl CLI is not installed. Install it for the
outline, breadcrumbs and Go to Symbol in ABL files." The buttons are
**Install**, **Not Now** and **Don't Ask Again**. The prompt shows with or
without an `oxabl.toml`.

**Install** downloads the newest release from GitHub (on Windows the zip
`oxabl-x86_64-pc-windows-msvc.zip`, from which it takes `oxabl.exe`), checks its
SHA-256, runs `oxabl --version` on the downloaded file, and only then replaces
`~/.local/bin/oxabl` (on Windows `%LOCALAPPDATA%\oxabl\bin\oxabl.exe`; the
directory in `OXABL_INSTALL_DIR`, when set). It writes
`~/.local/share/oxabl/install.json`, which tells `oxabl self-update` that this
binary is its own. Then it starts the language server, and in a project the
build. Any
failure installs nothing and shows the reason.

The command **oxabl: Install or Update the CLI** does the same on request. For
a binary that the installer put there, it runs `oxabl self-update` instead. It
never changes a binary that it did not install. A binary that is too old for
the build (it has no `oxabl build --yield`) is updated the same way when it is
managed. Otherwise one message says that it needs a newer oxabl.

A platform-specific VSIX already carries a binary for the editor, so it needs
no install for the language server. The command still installs the CLI for
your terminal and for agents, and keeps it up to date. When that CLI is not
older than the bundled binary, the editor runs it, so the editor, the terminal
and agents run one version. If a file that the installer did not write is at
the install path, the command does not replace it.

With a bundled binary the extension shows these notices. Each shows once for
each extensions folder and has **Don't Show Again**:

- Your CLI is older than the bundled binary, and `oxabl.updates` is `notify`
  or `off`. The editor runs the bundled binary. **Update** updates the CLI.
- An `oxabl` that the installer did not write (for example from
  `cargo install`, or on `PATH`) has another version than the bundled binary.
  The editor does not run it. **Use <path> in the Editor** opens the
  `oxabl.server.path` setting; the extension never writes this setting itself.
  Two oxabl versions that work on one folder stop each other's daemon, so run
  one version.
- You declined the install earlier. The extension now carries the CLI, and
  language features are on. `oxabl.enable` and `oxabl.build.enable` turn them
  off.

Released binaries: Linux x86_64 (a static binary, also for Alpine) and Windows
x86_64. A platform-specific VSIX carries one of them.

## Documentation view

The extension reads the Progress documentation for you, in the editor. It sends a request to the Progress documentation site only when you open a page, a table of contents or a search, as a browser does. It never fetches pages ahead, and it ships no page. A page that you open is saved on your machine, in the extension's storage, and nowhere else.

- **At the cursor.** Put the cursor on a keyword, a built-in function, a system handle, an attribute or method of a handle, a built-in class, or a member of a built-in class, and press `Shift+F1` (or use **oxabl: Open Documentation at Cursor**, also in the editor context menu). The language server says what the name is, so the page is the one for that name, not for the word. A name of your own code has no page.
- **The right version.** The page comes from the documentation of the OpenEdge version of the project: `proversion` of `[workspace.preprocessor]` in `oxabl.toml`. **oxabl: Switch Documentation Version** or `oxabl.docs.version` picks another one. A page that the version does not have says so and offers the nearest versions.
- **The tree.** The **ABL Documentation** view in the Explorer shows the table of contents of the version, once you load it. It reads the saved copy and sends nothing.
- **Search.** **oxabl: Search the Documentation** finds a keyword, a class or a member as you type, with one typo allowed, from the saved table of contents. It works offline once the table is saved.
- **Hover.** Hover on a built-in shows its title and the link. Once you have opened its page in the view, hover also shows the first sentence of the saved page. Hover never fetches a page. `oxabl.docs.hover` turns the line off.
- **Offline.** A saved page shows with a note when the site cannot be reached. A page that is not saved says that the view is offline and keeps a link to the website.
- **The cache.** A saved page is requested again after `oxabl.docs.cacheDays` days. The cache holds at most 64 MiB. **oxabl: Clear the Documentation Cache** empties it.

The page is shown with no script from the page: the view allows only its own script and writes only safe tags. See `docs/design/documentation-view.md` in the repository.

## Coding agents

The command **oxabl: Install agent skill** runs `oxabl skill install` with the oxabl binary that the extension uses. It installs the skill for your user, not for a project: one copy in `${XDG_DATA_HOME:-~/.local/share}/oxabl/skills/oxabl/`, linked from `~/.agents/skills/oxabl` and `~/.claude/skills/oxabl`, so coding agents know how to run `oxabl check`, `format`, `build` and the other commands in every project. A message shows the path and state of the store and of each link, or the error. The extension never installs the skill by itself and asks no question. An entry that oxabl did not install is not replaced; run `oxabl skill install --force` in a terminal to move it to `~/.local/share/oxabl/skill-backups/` (outside the skills folders) and install. The command needs an oxabl with `oxabl skill` (6.1.0 or newer).

### Language model tools

The extension gives agents in the editor (Copilot agent mode and others) eleven tools that ask oxabl. They need VS Code 1.95 or newer and the oxabl language server. Pick them in the tools list of the chat, or write `#oxablCheck` and the like in a prompt. They answer from the same analysis as the editor, over your unsaved text, and give the answers of `oxabl mcp`.

| Tool | Reference | What it gives the agent |
| --- | --- | --- |
| `oxabl_check` | `#oxablCheck` | The findings (parse errors, semantic errors, lint) of a file, or of every program of the workspace when no `path` is given. |
| `oxabl_explain` | `#oxablExplain` | The database effects of a program: the tables each routine reads, writes and locks, and what it calls. `line` selects one routine. |
| `oxabl_effects` | `#oxablEffects` | The routines of the workspace that read, write or lock a table. |
| `oxabl_expand` | `#oxablExpand` | The file after preprocessing: includes, `&IF` branches and `{&name}` references resolved. |
| `oxabl_references` | `#oxablReferences` | Where a name is used. Give `path`, `line` and `column`, or the `name` (with `path`, its first appearance in that file; without, its declaration in the workspace). |
| `oxabl_definition` | `#oxablDefinition` | Where a name is declared. Same inputs as `oxabl_references`. |
| `oxabl_compile` | `#oxablCompile` | The messages of the OpenEdge compiler for one file. It writes no r-code. |
| `oxabl_xref`, `oxabl_listing`, `oxabl_debug_listing` | `#oxablXref`, `#oxablListing`, `#oxablDebugListing` | The XREF (text), the compiler listing or the debug listing of one file from the OpenEdge compiler. They write no r-code. |
| `oxabl_build` | `#oxablBuild` | Builds the project with `oxabl build`, as the build loop does, and writes r-code. Optional `files`: files to treat as changed, and the units that reach them compile too. It gives the counts (compiled, fetched from a cache, up to date, failed) and the compiler messages of each failed unit. A second call with nothing changed compiles nothing. |

`oxabl_compile`, the three views and `oxabl_build` run the worker command of `[build.workers]` in `oxabl.toml`, so each asks you to confirm each call. The question of the first four names the file, the folder, and the command and the environment variables that the language server reports. The question of `oxabl_build` names the project folder, the command that `oxabl build --print-config` reports with your `oxabl.build.args`, the environment variables of that command, where the r-code goes and the files it treats as changed. `oxabl_build` builds only what the question named: when the project, its command or its environment changed after the question (also while the call waited for another build), the list of environment variables was too long to show, or the setup could not be read, it builds nothing and says so. The question is a confirmation of one call, not a lock on `oxabl.toml`: an agent that can edit that file can change what the build loop runs. None runs in an untrusted workspace, and none uses a file outside the workspace folder (a link to one counts as outside).

`oxabl_build` is the build of the editor: it uses the project's `oxabl.toml`, its output, its store and its cache, shows its progress in the status bar and its messages in the Problems panel, and never runs beside another build of the project. When the build loop has a build running, the call waits for it and then builds what is left; a second `oxabl_build` call for the same project while one runs is told that a build is running. A file change does not stop a tool build. **oxabl: Cancel Build** and the cancel of the agent stop it as they stop a build of the editor, also while the call still waits for the loop's build. A window with several projects needs `files` of one project, or a `folder` that holds one.

When no worker command is configured, the answer says so and points to `oxabl_check`, which needs no OpenEdge. When no worker command is configured, its answer says so and points to `oxabl_check`, which needs no OpenEdge. The other tools work in an untrusted workspace and in a folder with no `oxabl.toml` (they use the defaults).

A `path` is absolute or relative to the workspace folder. When a tool reads the file itself (a `name` with a `path`), the file must be below the folder. A window with several folders needs an absolute `path`, or the `folder` input with the name of the folder. An answer holds at most 32 KiB, with at most 300 characters in a line, and says when it is cut. An input that does not fit the tool (a missing `path`, a `line` below 1) gives an error that names the input.

## Windows and WSL

oxabl runs natively on Windows x86_64 (`win32-x64`) and on Linux x86_64. In a
local Windows window the extension installs the Windows binary
(`oxabl.exe`, in `%LOCALAPPDATA%\oxabl\bin`), or uses the one bundled in the
`win32-x64` VSIX. The extension runs where the folder is: in a WSL window, it
runs in WSL, so the CLI is the Linux binary there.

A local Windows window of another architecture (for example `arm64`) has no
binary. When you open an ABL file there, the extension says "Released oxabl
binaries exist only for Linux x86_64 and Windows x86_64 (this is win32 arm64).
Open this file in a window connected to WSL for ABL language features." It
offers **Reopen Folder in WSL** (with the WSL extension; else **Open Docs**) and
**Don't Ask Again**. Highlighting still works there. On macOS and on other
CPUs, run `cargo install oxabl`.

## Build on open and on save

With an `oxabl.toml` that has `[build.workers].command` and `[build].output`
(or `[build].rcode = "beside-source"`),
the extension runs `oxabl build` for that folder. The build uses the local and
the remote cache of `oxabl build`, so a folder that someone else built needs
few compiles.

- It builds once when the folder opens, and shows one notification when that
  first build ends: "oxabl build finished: 450 units, 82% from cache (370
  local, 0 remote), 80 compiled in 1m 12s". It tells this once for each
  project; a later window and later builds show only the status bar. A first
  build that fails shows its error in every window.
- It builds again when you save a file, and when a `.p`, `.w`, `.cls`, `.i`,
  `.v` or `.df` file, `oxabl.toml` or `.oxabl/cache.toml` changes on disk. So
  an agent, a `git checkout` or another tool that edits files also starts a
  build. Changes in the output and state directories of the build, in `.git`,
  and of `.r` files start nothing.
- A burst of changes gives one build. The build waits for `oxabl.build.debounce`
  milliseconds of quiet (at most 5 seconds from the first change; file events
  from disk wait a little longer, because VS Code hands them over in batches).
  At most one build runs for a folder. A change while a build runs stops that
  build once (`SIGINT`, the same as Ctrl+C) and starts one new build after the
  burst. The newest change always wins.
- The extension starts `oxabl build` with `--yield`. If you start `oxabl
  build` in a terminal while the extension builds, your build stops the
  extension's build and the extension builds again after yours. A build that
  you start without `--yield` is never stopped. Two windows on one folder do
  not stop each other: the build of the second window waits for the first, then
  finds its work up to date.
- A folder builds only when `oxabl build --print-config --json` shows
  `build.workers.command` and a place for the r-code: `build.output`, or
  `build.rcode = "beside-source"`. The extension reads this again when
  `oxabl.toml` changes. When the CLI cannot read `oxabl.toml` (for example, a
  CLI that is older than a key in it), an error notification gives the reason
  and the folder does not build. Update the extension before the CLI.
- With `build.rcode = "beside-source"`, each build writes a `.r` file beside
  each source. A `.r` file starts no build. VS Code itself still watches these
  files and shows them in the Explorer. To stop that, add `**/*.r` to the
  settings `files.watcherExclude` and `files.exclude`:

  ```json
  "files.watcherExclude": { "**/*.r": true },
  "files.exclude": { "**/*.r": true }
  ```

  The `.gitignore` of the project must ignore `*.r`. oxabl does not write a
  `.gitignore` into the source directories.
- No build runs in a folder that you did not trust (**Workspaces: Manage
  Workspace Trust**), because a build runs the worker command from
  `oxabl.toml`. The build starts when you grant trust. The settings
  `oxabl.server.path` and `oxabl.build.args` are not read from an untrusted
  folder.

The status bar item on the left shows the state. While a build runs, a
spinner turns next to it:

| Item | Meaning |
| --- | --- |
| `oxabl: preparing` | The build starts. |
| `oxabl 120/450 · 97% cached` | Units done (from a cache or compiled) of the units this build rebuilds, and the share of the workspace that needs no compile: units up to date plus units a cache gave, rounded down, so 100% means nothing compiles. The tooltip says how many units this build rebuilds and how many of the workspace were up to date before it. For the first build of a large project (no unit up to date, 500 units or more) it also says that the build can take 10 minutes or more and that later builds compile only what changed. It does not change while units finish, so it stays readable. |
| `oxabl` with a check mark | The build succeeded. It hides after 3 seconds. |
| `oxabl: 2 failed` | Units failed. It stays until the next successful build. Click it to open the Problems view. |
| warning | The build could not run (exit code 2, 3 or other). The tooltip has the first line of its error output. Click it to open the build log. |
| `oxabl: build running elsewhere` | Another process took over the workspace. The extension builds again when it is done. |

The compiler messages of each unit show in the Problems view, as the source
`oxabl build`. A build replaces the messages of the units it compiles and
clears those of the units it took from a cache. A build that you cancel keeps
the messages of the units it did not reach. A configuration error (exit code
2) also shows an error message with **Show Build Log**.

A unit without a compile key compiles at every build, and no cache holds
it. The report of each build (`--report`) says which units have none. When
the reason names a setting that is missing, such as `[workspace.sources].dlc`,
or when a tenth of the workspace has no key, one warning names the count and
the reason. It shows once for each project and reason, not at every start of
VS Code: the setup of the project is not complete. A unit of
encrypted source has a key from every file below the workspace root and below
the `$DLC` directories of its PROPATH, so a change of any file there compiles
it again. A few encrypted units with no key (for example when a directory cannot
be listed) show only in the tooltip and the build log. The variables
of a login profile reach the build only through VS Code: after you change
`OXABL_DLC_SOURCES`, start VS Code again from a session that has it.

A build starts one worker for each CPU, at most 8. To use every core, set
`count` in `oxabl.toml`, or pass `--workers` for your machine only with
`"oxabl.build.args": ["--workers", "16"]`:

```toml
[build.workers]
count = 16
```

Each worker is one OpenEdge batch client with its own database connections,
so the databases must accept that many more connections.

## Run a program and open the OpenEdge tools

**oxabl: Run Program** (also the play button in the title bar of a `.p` or `.w`
file) runs the active program in a new OpenEdge session in a terminal. **oxabl:
Run Startup Procedure** runs the `startup` of the `[run]` table. **oxabl: Open
Data Dictionary**, **Open Procedure Editor**, **Open ProEnv** and **Open
AppBuilder (Windows)** open the OpenEdge tools with the same settings. The
terminal keeps the output and says the exit code, then waits for Enter. `oxabl
run` works in a Linux, macOS, WSL or native Windows window. On Windows the
terminal is PowerShell, `gui` mode starts `prowin.exe`, the Data Dictionary and
the Procedure Editor are the graphical tools, and the AppBuilder (`_ab.p`) is
available. The AppBuilder needs Windows: elsewhere the command says so.

The session uses the settings of the workers: the command of
`[build.workers]` (its `.pf` connects the databases), its `env`, and a PROPATH
made from the r-code directory and `include_paths`. A `[run]` table holds only
what differs:

```toml
[run]
mode = "batch"          # or "character"
startup = "main.p"
parameters = ["-param", "demo"]
```

The first run of a command from `oxabl.toml` shows the command and asks. A
second program of the same command starts with no question, and a change of
the command, its variables, its directory or the content of a `-pf` file asks
again. **oxabl: Forget Approved Run Commands** makes each command ask again. A
workspace that is not trusted runs nothing. Without OpenEdge (`DLC` is not set
and `_progres` is not on the `PATH` or in `$DLC/bin`), one message says what to
install or set.

The OpenEdge runtime runs the r-code of a program before its source. A run waits
for the build of the project to end, and warns when the r-code that it finds
first is older than its source (the message names both files). Build the project
again to fix it. The same session starts from a terminal with `oxabl run`, which
prints the same warning. See `docs/design/build-tool/config.md` (the `[run]` table) and
`docs/design/vscode-extension.md`.

The commands **oxabl: Build**, **oxabl: Cancel Build** and **oxabl: Show Build
Log** do what their names say. The build log is the output channel `oxabl
build`.

## Debug a program

**oxabl: Debug Program** (also the debug entry next to the play button in the
title bar of a `.p` or `.w` file, and F5) starts the active program in a new
OpenEdge session under the debugger. Set a breakpoint in any ABL file first. The
session stops at the breakpoint and the editor shows the line and the call
stack. Continue, Pause, Step Over, Step Into, Step Out and Stop work. The
variables come in a later step, so the Variables view is empty. The Debug
Console shows the output of the program. Stop ends the OpenEdge session, and so
does the end of the program.

The debugger is `oxabl debug-adapter`, a Debug Adapter Protocol server, run with
the binary that the extension already found. The AVM needs debugging enabled for
its installation (`proDebugEnable -enable-all`, run once by an administrator).
See `docs/design/debugger.md`.

The command comes from `oxabl.toml`, as for **Run Program**: the command of
`[build.workers]` (its `.pf` connects the databases), its `env`, its root and
the PROPATH. The extension asks `oxabl run --print-command --json --mode batch`,
puts the debugger's wrapper program in the place of the program, and gives the
adapter the result. Behind `docker exec` or `podman exec`, it also gives the
container the PROPATH (`-e PROPATH={propath}`), because the variables of the
process do not reach it. The debugger ends an AVM in a container with `kill
-KILL` when the protocol cannot stop it; `terminateCommand` sets another command.

When `[build.workers].command` is `docker exec` or `podman exec`, a launch without `launch.json`
cannot work: the AVM in the container cannot read the wrapper that the debugger writes in the
temporary directory of this machine. The debugger refuses it before it starts, and asks for a
`launch.json` configuration with `wrapperPath`, `wrapperAvmPath`, `host` and `port`, starting from
the "Debug in a container" example below (Add Configuration gives the "oxabl: Launch in a container"
snippet).

A breakpoint can have a condition, a hit count and a log message (right-click the
red circle, **Edit Breakpoint**). A condition compares variables, parameters,
fields of the current record and array items with literals, with `AND`, `OR` and
`NOT` (`ipNum > 3 AND ttItem.itemName = "one"`). Text that differs from its literal
only in case is not decided, because the debugger cannot see whether a variable is
`CASE-SENSITIVE`: the program stops and the Debug Console says why. The hit count is `= n`, `>= n` or
`% n`. A message has `{expression}` parts, and the breakpoint with a message
writes it to the Debug Console and never stops. The debugger reads these texts
itself and never runs program code to decide a stop. A text that it does not read
(a function, a method, a property) is not set, and the breakpoint says why. In a
class file a condition cannot read a value. See `docs/design/debugger.md`.

You can debug more than one program at once, for example with a compound launch.
Each session has its own debug port, wrapper and Debug Console. Two configurations
that name the same `port` or `wrapperPath` cannot run together.

F5 with no `launch.json` debugs the active file. A `launch.json` with
`"type": "oxabl"` sets more. Its snippets (**Add Configuration**) give a launch
with the command of `oxabl.toml`, a class, a command of your own, a command in a
container, and an attach.

```json
{
  "version": "0.2.0",
  "configurations": [
    {
      "type": "oxabl",
      "request": "launch",
      "name": "Debug the current program",
      "program": "${file}",
      "stopOnEntry": false
    },
    {
      "type": "oxabl",
      "request": "launch",
      "name": "Debug in a container",
      "command": ["docker", "exec", "-i", "-e", "PROPATH={propath}", "-w", "{root}", "dev", "_progres", "-b", "-p", "{wrapper}"],
      "program": "${file}",
      "root": "/work",
      "propath": ["/work"]
    },
    {
      "type": "oxabl",
      "request": "attach",
      "name": "Attach to an AVM with -debugReady",
      "host": "127.0.0.1",
      "port": 9999
    }
  ]
}
```

To debug code that a PASOE agent runs, set `pasoe` in the configuration:

```json
{
  "type": "oxabl",
  "request": "launch",
  "name": "Debug with the erp agent",
  "program": "${file}",
  "pasoe": { "instance": "/psc/wrk/erp", "application": "erp" }
}
```

The debugger reads `conf/openedge.properties` in the instance directory (and only reads: it starts,
stops and changes nothing, and it does not attach to the agent). The AVM that it starts gets the PROPATH
of the agent (after the entries of `propath`), the startup parameters of the agent (`agentStartupParam`,
with its `-pf` files and `-db` connections) and runs `program` or `class` under the debugger. The
dialog of the first launch shows what it read: the file, the PROPATH and its section, the parameters
(the value of `-P` is hidden), the connections, the `-pf` files and the lines that it did not
understand. A `-pf` file that this machine cannot read (an instance in a container) is named, and the
dialog asks at every launch. `avmInstance` is the instance directory as the AVM sees it (for
`${CATALINA_BASE}`); `variables` gives a value for any other `${NAME}` of the file, and a reference with
no value stops the launch; so does a value that the reader could not split the same way as the agent (a comma in a PROPATH entry, white space or a quote in a startup parameter). The AVM keeps the first connection of a database and only warns about a second one, so with a command from `oxabl.toml` the extension leaves out its `-pf` and `-db` words (the dialog lists them) and the agent's parameters connect the databases. In a `command` of `launch.json`, the words stay and the command's connection wins over the agent's. The extension also gives the adapter the hash of the file that the dialog showed, and the launch fails when the file changed after the question.

A field that you set wins over the command of `oxabl.toml`; `env` adds to it. With
`command` set, nothing is read from `oxabl.toml`. `program` is a procedure (a
file of the workspace, or a name on the PROPATH); `class` starts a class with
`NEW`. **Debug Program** does not start a `.cls` file on its own.

The first launch of a command asks, in a modal dialog that shows what runs: the
command with `{wrapper}`, `{root}` and `{propath}` replaced as the adapter
replaces them, the variables the process gets, the directory, `root`,
`wrapperPath`, `wrapperAvmPath`, the `host` the debugger connects to, the
PROPATH and, when set, the terminate command. It says whether the command comes
from `oxabl.toml` or from `launch.json`. The program is not part of the
question, so the same command debugs another program with no question. A change
of the command, a variable, the directory, `root`, the wrapper paths, the `host`,
the `-pf` content or the terminate command asks again, and so does a change of
the PROPATH when a command word uses `{propath}`, `env` names a `PROPATH`, or the
command is in `launch.json`. `cwd` and `wrapperPath` must be absolute, and the directory of `wrapperPath` must be yours and closed to
your group and to others. The content of the `-pf` files that a `-pf` file names, and of the file of a
`PROSTARTUP` in `env`, is part of the key too. A file that this machine cannot read (a path inside a
container), a `-pf` or a `PROSTARTUP` inside a shell string, or too many nested files, cannot be
checked: the dialog says so, asks at every launch and keeps no approval. The adapter removes an
existing file at `wrapperPath` only when it is an old wrapper of its own; any other file stops the
launch. An attach to a `host` other than this machine asks first (host and port); an attach to
`127.0.0.1`, `localhost` or `::1` asks nothing. **oxabl: Forget
Approved Run Commands** makes each run and debug command ask again. A workspace
that is not trusted starts no debugger, no adapter and no AVM; an attach is
refused too.

## Updates

VS Code does not update an extension that you installed from a VSIX. So this
extension reads GitHub Releases itself. The `oxabl.updates` setting controls
what it does:

| Value | Behaviour |
| --- | --- |
| `auto` (default) | Checks, then downloads, verifies and installs a newer version. A message asks you to reload the window. |
| `notify` | Checks, then asks before it installs. You can update, read the release notes, or skip that version. |
| `off` | Never checks by itself. |

When VS Code's `extensions.autoUpdate` setting is `false`, `auto` acts as
`notify`.

How the check works:

- It asks `api.github.com` at most once a day, while VS Code runs. It checks
  when the extension starts and again every 6 hours, and the 24-hour limit
  applies to both. It never delays the editor. A check does nothing when
  `oxabl.updates` is `off` at that moment.
- It looks only at releases of the extension (tags `oxabl_vscode-v<major>.<minor>.<patch>`).
  It ignores drafts and pre-releases.
- It checks the SHA-256 of the VSIX against the checksum file of the release.
  On a mismatch it installs nothing.
- Each download goes to its own temporary folder, which is removed after the
  install. Two windows that check at the same time do not share a file.
- After an install, the extension keeps a note for the current VS Code
  profile. While the note is valid and the installed folder still exists, it
  reports the version that waits for a reload and downloads nothing. Another
  profile does not see the note, so it gets the update too: VS Code adds the
  version that is already on disk to that profile.
- Any failure installs nothing. An automatic check stays silent and writes the
  reason to the **oxabl** output channel.
- It never installs a version older than the one that runs.
- It takes the VSIX of your platform when the release has it, so an extension
  without the CLI moves to one that carries the CLI. It takes the universal
  VSIX when the release has no VSIX for your platform. An extension that
  carries the CLI only takes the VSIX of its own platform. A move happens only
  with a newer version. An extension at 0.15.0 or older knows only the universal
  VSIX, so it gets the CLI one release later. For which binary the editor runs, see
  [Install the oxabl CLI](#install-the-oxabl-cli).
- It talks to GitHub with Node's `http` and `https` modules, which VS Code's
  proxy support covers.

To check by hand, run **oxabl: Check for Updates** from the Command Palette.
It always checks, in every mode, and tells you the result. A manual check also
offers a version that you skipped, and it says so when it cannot find a
complete release (no extension release, or the newest one is not finished
yet). It says "up to date" only when the newest release is not newer than the
version that runs. When the newest version is already in the extensions folder,
it asks you to reload the window.

### The CLI

The same check also updates the `oxabl` binary, but only one that the
installer or this extension installed (the install record names it). It asks
the binary (`oxabl self-update --check --json`) whether a newer release
exists. With `auto` it runs `oxabl self-update`, shows "oxabl CLI updated to
vX.Y.Z" in the status bar and restarts the language server on the new binary.
With `notify` it asks first, with the same three buttons. A manual check also
says when the CLI is up to date. A binary from somewhere else (`cargo install`,
a path in `oxabl.server.path` that the installer did not write) is never
touched; the output channel says so. The binary bundled in a platform-specific
VSIX is never updated on its own: it updates with the extension. The check
still updates a managed CLI beside it, and the editor runs that CLI when it is
not older than the bundled binary. `OXABL_NO_SELF_UPDATE` stops the
automatic CLI check too. Outside VS Code, a managed binary still checks by
itself once a day when you run it.

## Settings

| Setting | Default | Description |
| --- | --- | --- |
| `oxabl.enable` | `true` | Enable the language server. A change applies at once. |
| `oxabl.server.path` | `""` | Absolute path to `oxabl`. Empty means: the CLI that the extension installed, when it is not older than the bundled binary; the binary bundled in the extension; then `~/.local/bin/oxabl` (on Windows `%LOCALAPPDATA%\oxabl\bin\oxabl.exe`), then `PATH`. |
| `oxabl.build.enable` | `true` | Build when the folder opens and when files change. The commands work in either case. A change applies at once. |
| `oxabl.build.debounce` | `500` | Milliseconds of quiet before a build starts. |
| `oxabl.build.args` | `[]` | Arguments added to `oxabl build`, for example `["--config-overlay", "/path/overlay.toml"]`. They also go to the call that reads the build setup. |
| `oxabl.updates` | `auto` | `auto`, `notify` or `off`. See [Updates](#updates). |
| `oxabl.trace.server` | `off` | Trace the JSON-RPC traffic with the server, for debugging. |
| `oxabl.semanticTokens.enable` | `true` | Colour names by what they are, from the language server. The grammar colours everything else. A change applies at once. |
| `oxabl.referenceLenses.enable` | `false` | Show the number of references above each declaration. Each lens runs a search when it comes into view. A change applies at once. |
| `oxabl.completion.callArguments` | `fill` | What a procedure, function, program, method or constructor chosen from completion writes after its name: `fill` (one placeholder for each parameter), `parentheses` or `none`. A change applies at once. |
| `oxabl.outline.includes` | `true` | Show the declarations of include files in the Outline view, the breadcrumbs and Go to Symbol in File, under the `{file.i}` reference. A change restarts the language server. |
| `oxabl.inlayHints.locks` | `true` | Show the lock a read takes when it names none. A change applies at once. |
| `oxabl.inlayHints.index` | `true` | Show the index oxabl expects a search to use. Needs no strict rule. |
| `oxabl.inlayHints.scope` | `true` | Show where a raised buffer scope starts and ends. |
| `oxabl.inlayHints.transactions` | `true` | Show where an implicit transaction starts and ends. |
| `oxabl.inlayHints.parameters` | `false` | Show the name of the parameter before each argument of a call that resolves to one declaration. |

| `oxabl.docs.enable` | `true` | Show the ABL Documentation view in the Explorer. The commands work with it off. |
| `oxabl.docs.version` | `auto` | The OpenEdge version of the documentation: `auto` (the `proversion` of the project), `12.2`, `12.8` or `13`. |
| `oxabl.docs.hover` | `true` | Show one line of a saved documentation page in the hover of a built-in. Hover never fetches a page. |
| `oxabl.docs.cacheDays` | `30` | Days before a saved page or table of contents is requested again. |

Lint and style rules are not VS Code settings. They live in `oxabl.toml`.

## Other ABL extensions

Another ABL extension can contribute its own grammar for the `abl` language.
Then two grammars compete for the same files, and VS Code picks one. If the
colours look wrong, disable the other extension.

## Companion extension

[Even Better TOML](https://marketplace.visualstudio.com/items?itemName=tamasfe.even-better-toml)
is optional. With it, `oxabl.toml` gets completion and validation from the
schema that this extension ships.

## Building from source

From the repository root:

```bash
bash clients/vscode/scripts/build-vsix.sh --install
```

This script regenerates the `oxabl.toml` schema, bundles the extension with
esbuild, packages a `.vsix` with `vsce`, and installs it into VS Code.

To package a VSIX that carries a binary, name its target and the binary (and
the checksum file, which the script checks before it packages):

```bash
bash clients/vscode/scripts/package-vsix.sh dist \
  --target linux-x64 --binary path/to/oxabl --sha256 path/to/oxabl.sha256
```

The result is `dist/oxabl-vscode-<version>-linux-x64.vsix`. `--target win32-x64`
takes `oxabl.exe` or the release zip.
