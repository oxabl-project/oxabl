# Code actions

The language server answers `textDocument/codeAction`. It sets `codeActionProvider` to the kinds that its providers own. The VS Code extension needs no provider code: `vscode-languageclient` registers the provider from the server capability.

The source actions rewrite the whole file, or a selection of it:

| Kind | Title | What it does |
|---|---|---|
| `source.fixKeywordCase.oxabl` | Fix keyword case | Writes every keyword in the letter case of `keyword_case` in `[workspace.style]`. |
| `source.expandAbbreviations.oxabl` | Expand keyword abbreviations | Writes each abbreviated keyword in full (`DEF VAR` to `DEFINE VARIABLE`, `INT` to `INTEGER`), in the letter case of `keyword_case`, or of the word it replaces under `Preserve`. |
| `source.organizeImports.oxabl` (also asked for as `source.organizeImports`) | Organize USINGs | Sorts the `USING` statements, removes those that nothing uses and adds those that a `NEW` needs and one class resolves. |
| `source.stripAppBuilder.oxabl` | Strip AppBuilder markup | Removes the lines that the AppBuilder writes to find its sections. Keeps all code. |

`oxabl fix --keyword-case`, `--expand-abbreviations`, `--organize-usings` and `--strip-appbuilder` apply the same edits to files, so CI can use them.

## Layers

```
oxabl_formatter::keyword_fix   the edits, and the guard that checks them
oxabl_pipeline::SourceAction   the kinds and titles; FormatPipeline::source_action_edits
oxabl_pipeline::usings         organize USINGs (the block, the scan, the guard)
oxabl_pipeline::appbuilder     strip AppBuilder markup
oxabl_pipeline::refactor       extract variable and inline variable
oxabl_lsp::code_action         one handler, a list of providers
oxabl (fix_cmd.rs)             oxabl fix
```

The edits are computed below the language server, from the raw text of one file and the resolved style, so the CLI and the browser client can call the same code. The server only turns byte edits into `TextEdit`s in the negotiated position encoding. The analysis is the raw unit of the buffer that the daemon keeps for each revision (`docs/design/shared-unit.md`), so a request does not lex or parse the buffer again. The formatter's raw-text rule holds: the edits are byte ranges of the file on disk or in the buffer, never of an expansion.

The analysis needs no daemon method of its own. The server runs in the daemon, as for format and format selection (`docs/design/range-formatting.md`).

## One handler and a list of providers

`oxabl_lsp::code_action` has one handler for `textDocument/codeAction`. It reads the request once into an `ActionContext` (the buffer, its raw unit, the range as bytes, the kinds the client wants) and asks each provider in `PROVIDERS` whose kinds the client wants. A provider implements `ActionProvider`:

- `kinds()` gives the kinds it can return. The server lists the kinds of all providers in `codeActionKinds`, and skips a provider when the client wants none of them.
- `provide(ctx, out)` adds `CodeAction`s, and the refusals that the log shows, to `out`.

A requested kind matches itself and its children: `source` matches `source.fixKeywordCase.oxabl`, `source.fix` matches nothing. A client that sends no `only` wants every kind.

A refusal is the reason that an action is not offered, for example a file that does not parse. It goes to `window/logMessage`. A refusal that points to a defect in oxabl (a tripped guard, a panic) also gets a `window/showMessage` warning. A parse error is the state of the buffer, so it never gets one.

The handler returns `[]` when the buffer is not open, and when `format = false` in `[workspace.features]`. The source actions rewrite the file to the style, as the formatter does, so they follow the same switch.

## When the server computes

A client asks for code actions at each cursor move, to show a light bulb. A source action costs one parse of the whole file, so the server computes it only when the client names its kind (`context.only`: the source action menu and `editor.codeActionsOnSave` of VS Code set it), or when `triggerKind` is `Invoked` or absent. An automatic request with no `only` gets none. The refactorings analyse the file and follow the same gate.

## Refactorings

`RefactorProvider` (`oxabl_lsp/src/refactor.rs`) has the kinds `refactor.extract.variable.oxabl` and `refactor.inline.variable.oxabl`. Their rules are in `docs/design/refactorings.md`. A refactoring that is not offered for a reason writes that reason to `window/logMessage`. A selection that is no expression, or a cursor that is on no local variable, gives no action and no message.

## Selection

A range is a selection when it is not empty and does not cover the whole file. The action then holds only the edits of the keywords that overlap the range, and its title ends in "in selection". An empty range (a cursor) and a range over the whole file give the whole-file action. A keyword that the range touches only in part is touched.

## What a keyword fix touches

The rules are in `oxabl_formatter/src/keyword_fix.rs`. In short:

- A token the lexer classed as a keyword, that the formatter's own name rules (`keywords::name_uses`) do not take for a name. The formatter's keyword pass (`oxabl format` with a `keyword_case`, or `keyword_abbreviation = "AbbreviateNothing"`) reads the same rules, so a rule below holds there too.
- Never an identifier, literal or comment, an include or macro reference, or a token of a preprocessor directive line (`&SCOPED-DEFINE`, `&GLOBAL-DEFINE`, `&UNDEFINE`, `&MESSAGE`, the condition of `&IF` and `&ELSEIF`). The text of an `&IF` branch is raw text of the file, so a keyword in a branch that is not compiled is fixed too.
- Never a word of a file name. The compiler finds a file by its spelling (on UNIX the lookup is case-sensitive), and an unquoted name is lexed as several words, so `RUN src/init.p` would become `RUN src/INITIAL.p` and run another program. A run of tokens with no whitespace between them that holds a `/` or a `\` is one file name, unless it holds an operator or a parenthesis and no file-taking word comes before it (`a/int(a)` is a division). So is a run that holds a `.` between two word characters after a word that takes a file name (`RUN`, `COMPILE`, `INPUT FROM`, `OUTPUT TO`, `THROUGH`, `FILE`, the `OS-` file statements), and so is the first word after such a word, with no period or slash (`INPUT FROM init.`, `RUN init.`), unless it is a keyword that takes the place of a file (`TERMINAL`, `VALUE`, `PRINTER`, `OS-DIR`, `CLIPBOARD`). The words between `INPUT` or `OUTPUT` and `FROM` or `TO` can be a named stream (`INPUT STREAM s FROM init.txt`). `OS-COPY`, `OS-RENAME` and `OS-APPEND` take two file names. A period between two names (`b.Class`) is a field, not a file.
- Never a word of command text. The shell reads the words after `UNIX`, `DOS` and `OS-COMMAND` as written, so `UNIX cp input.txt def.txt` must not become `UNIX cp INPUT.txt DEF.txt`. The statement keyword and its leading options (`SILENT`, and for `OS-COMMAND` also `NO-WAIT` and `NO-CONSOLE`) take the style's case. Every other word up to the period that ends the statement is command text: no case change, no expansion. A period that touches the next token (`input.txt`) is part of a word, and a period that comes after a space or a line break, or ends the file, ends the statement. A `VALUE(...)` argument is an ABL expression and keeps the normal rules (`VALUE` itself is recased, a `VALUE` with no `(` after it is a word of the command). The program and the arguments after `THROUGH` or `THRU` of `INPUT`, `OUTPUT` and `INPUT-OUTPUT` are command text in the same way, up to the first option of the phrase: `ECHO`, `NO-ECHO`, `MAP`, `NO-MAP`, `CONVERT`, `NO-CONVERT` or `UNBUFFERED`, found by its text, so an argument spelled like one of them ends the command; the options and what follows them take the normal rules. An abbreviated option is not found, so it stays part of the command, which fails closed. The lexer reads `&1` of `2>&1` as a comment to the end of the line, so a statement ends at a period that ends such a comment. The rule is `command_words` in `oxabl_formatter/src/name_rules.rs`.
- Never a class name. The compiler finds a class by its file name, so `AS Variable` is the class `Variable.cls` and `AS VARIABLE` is an error (a class shadows a keyword). The words that are class names: the operand of `NEW`, the type of `CAST` and `TYPE-OF`, the word before a `:` that a member follows (`Format:Instance`, except a system handle such as `SESSION`; `Session:Instance()` is a class when the file has or may have a `USING`), and a word after `AS` or `RETURNS`, the return type in a method header (`METHOD PUBLIC Foo Bar()`), or the type of a `VAR` statement, that is not a built-in data type; the argument of `GET-CLASS`; the arguments of a generic type (`List<Map>`); the name of a constructor or destructor; and a parameter with a type and no name in a `FUNCTION` header. An abbreviation of a built-in type that is written in the case of a class (`Log`, `Int`, `Char`) is a class when the file has a `USING` statement, or an include reference that can bring one. `int`, `INT`, `integer` and `Integer` stay keywords. A class of the same package needs no `USING`: for such a file, a class named like a built-in type (`Int`) is a limit that no token can show. The rules are in `oxabl_formatter/src/name_rules.rs`.
- Never a member after `:` or `::`: not recased and not expanded (`o:Init()` stays, `JsonObject:Add` is not `:ADD`). A built-in attribute (`h:Label`) cannot be told from a user member by its tokens, so it keeps its spelling too.
- Never a declared name. A variable, a field, a parameter, a buffer, a temp-table, a stream, a frame, a procedure, a function, a method, a property or a label can be spelled like a keyword (`DEFINE VARIABLE procedure AS CHARACTER`), and the compiler keeps the spelling of such a name at run time (a widget name, a default label). The names come from the tree (the parser records the name of each declaration) and from the tokens (the word after the object of a `DEFINE`, and a word before `AS` or `LIKE`, for a statement that the parser skipped). Every word with the spelling of a declared name stays as written in the whole file, at the declaration, at each use, and where it is a keyword (`procedure p1:` in a file with a variable `procedure`): no token tells the two apart, so the rule fails closed. The rule is in `oxabl_formatter/src/declared.rs`.
- Never an expansion of `VAR`, the statement of its own (`VAR CHARACTER c.`, OpenEdge 11.7 and later). The lexer reads `var` as `VARIABLE`, but `VARIABLE CHARACTER c.` is a compile error. `var` is the abbreviation only when `DEFINE`, and nothing but modifiers and macro references, comes before it (`DEF VAR`, `DEFINE NEW SHARED VAR`); every other `var` keeps its spelling, in the case fix too. The rule is `var_statements` in `oxabl_formatter/src/name_rules.rs`. The same scan of the keyword index finds the spellings that are a keyword of their own and also abbreviate an expandable one: `asc`, `desc`, `disp`, `term`, `int`, `log` and `var`. Only `var` is a statement; `asc(x)`, `int(x)` and `log(x)` are functions, and a name such as `term` has the rules above.
- A word that touches a macro reference (`DEF{&x}`) is part of a longer word after expansion, so it is left alone.
- A word that is only an abbreviation of a keyword (spelled differently from the full keyword) may be a name instead (`term`, `init`), or a function with another meaning (`LOG(x)` is not `LOGICAL(x)`). It is respelled only when the file parses without error, the parser did not take the same word for a name anywhere in the file, the parser reads a member (`customer.term`, `h:persist`) as a name, so that word is left alone by the previous rule, and it is not in a statement or statement tail that the parser skipped without modelling. The data type after `AS` or `RETURNS` is the exception to the name rule: `AS INT` is a keyword, whatever `int(x)` is elsewhere. A letter case treats a word before `(` as a function and recases it.
- The set of expandable keywords is the generated `canonical_keyword` (`oxabl_formatter/src/keyword_spelling.rs`), which the formatter's `keyword_abbreviation = "AbbreviateNothing"` also uses. It holds the single-word keywords with a documented minimum abbreviation.

## Organize USINGs

The code is `oxabl_pipeline::usings`. The action has two kinds: `source.organizeImports.oxabl`, and its parent `source.organizeImports`, which editors send for their own "Organize imports" command. It follows `format` in `[workspace.features]` and the `only` gate of the other source actions. It always works on the whole file: a selection does not change it, because the `USING` statements are one block.

### The block

The action reads the `USING` statements at the top of the file, from the tokens of the text as written. Reading stops at the first statement that is not a `USING`, a `BLOCK-LEVEL` statement or a `ROUTINE-LEVEL` statement, at an include reference and at a preprocessor directive. A `USING` after that point is not read and is not changed. A `USING` that shares its line with other code stops the reading and the log says so.

- A *chunk* is one `USING` statement with its comments: a comment that is alone on the line right above it, and a comment that follows it on its line. A comment at the very start of the file is a header and is never attached. A comment that an AppBuilder directive line starts (`&ANALYZE-SUSPEND`) is not attached.
- A *group* is chunks on adjacent lines. A blank line, a comment that is not attached, or any other statement starts a new group.
- Each group is sorted by itself, and the groups stay where they are, with their blank lines. A group that has no `USING` left is deleted with the blank lines after it.

### The order

The compiler resolves a simple name through the imports in the order the file writes them (OpenEdge 12.8, measured):

- With `USING OpenEdge.Core.Collections.*.` and then `USING Progress.Collections.*.`, `DEFINE VARIABLE l AS List` is the non-generic `OpenEdge.Core.Collections.List`. In the other order the compile fails with error 20519 (`Progress.Collections.List` is a generic type). **The first matching wildcard wins.**
- Two explicit imports with the same simple name (`USING OpenEdge.Core.Collections.List.` and `USING Progress.Collections.List.`, then `NEW List()`) compile in the first order and fail with error 20519 in the other. **The first explicit import wins, with no ambiguity error.**
- **An explicit import wins over a wildcard, whatever their order.** `USING lib.util.*.` and then `USING app.x.Third.`: `Third` is `app.x.Third`. With `USING OpenEdge.Core.Collections.*.` and then `USING Progress.Collections.List.`, `AS List` is the generic `Progress.Collections.List` (error 20519).
- **A wildcard wins over the unnamed package.** With `USING lib.util.*.`, `AS Root` is `lib.util.Root` although `Root.cls` is in the unnamed package.
- **A wildcard wins over `Progress.Lang`.** With `USING lib.util.*.`, `AS Error` is `lib.util.Error` when `lib/util/Error.cls` exists, not `Progress.Lang.Error`.
- **The compiler does not look in the package of the file.** `CLASS app.x.A1` with `AS Third` and no `USING` is error 5638, although `app/x/Third.cls` exists.
- **A class does not resolve its own simple name.** In `CLASS app.y.Foo` with `USING lib.util.*.`, `AS Foo` and `NEW Foo()` mean `lib.util.Foo` (error 12927 when a method of `app.y.Foo` is called on it). With no `USING`, `AS Foo` is error 5638.
- **`GET-CLASS(Name)` reads `Name` through the `USING`s.** `USING lib.util.*.` and `GET-CLASS(Third)` compile; without the `USING` it is error 12886.

A sort must never change which class a name resolves to, and the class listing cannot show every class of a package, so oxabl cannot prove that two imports never give the same name. The rule is therefore:

- A wildcard never moves, and no `USING` moves across a wildcard. A wildcard is a fence.
- Between two fences (or the ends of the group), the explicit imports are sorted by the name of the import, compared byte by byte in lower case, and then by the `FROM` clause (none, `PROPATH`, `ASSEMBLY`). `app.model.Order` comes before `app.util.Logger`.
- A run of explicit imports in which two share a simple name (ignoring the letter case) is not sorted at all.

An explicit import wins over a wildcard whatever their order, but a sort still moves no import across a wildcard: it is the simplest rule that cannot change a name. A new `USING` joins the end of its group, and is sorted into the last run of explicit imports when the group ends in one. A chunk is moved as text: the statement, the `FROM PROPATH` or `FROM ASSEMBLY` clause, the letter case and the comments keep their spelling. A second `USING` of the same name and clause is a duplicate and is removed, also from another group.

A new `USING` is written as `USING <qualified name>.` in the keyword case of the style. With `Preserve` it takes the case of the first `USING` of the file. The line break is the one that the file uses. It joins the end of the last group. A file that has no `USING` gets a new block before its first statement, as the completion of a type does (`Preamble::insertion`), and never where oxabl cannot tell that a `USING` is valid (an include or a directive comes before the first statement).

### Which `USING` is unused

The scan counts the words that the file writes. It reads tokens, never comments. A word is a run of letters, digits and `_ - $ # %`, so `a.b.Foo` holds the words `a`, `b` and `Foo`. It reads three texts: the file as written, including the branches of `&IF` that are not taken; the expansion of the file (the include files and the macros); and the strings. The text of the `USING` statements themselves does not count.

- `USING a.b.Foo.` is used when the word `Foo` is written in code. `USING a.b.*.` is used when a word is the simple name of a class that the class listing finds directly in `a.b` (the include paths and the documented built-in classes).
- The listing does not hold the r-code classes of a package, the classes of a procedure library, the PROPATH entries outside `include_paths`, or the classes that the documentation of the built-in classes lacks. A wildcard can therefore supply a class that no word of the listing shows. `USING a.b.*.` is removed only when every type name that the file writes resolves without it (see the table).
- A `USING` that nothing uses is removed only when no rule below keeps it. Each kept `USING` gets a reason. The code action title names it (`Organize USINGs (keeps 1 that may be needed: ...)`), the log of the server lists each one, and `oxabl fix` prints one line for each on stderr.

| The doubt | The reason | What stays |
|---|---|---|
| A word of the `USING` is written in a string (`"Helper"`, `"app.util.Helper"`) | `` `helper` is written in a string `` | That `USING` |
| `DYNAMIC-NEW`, `DYNAMIC-INVOKE`, `DYNAMIC-ENUM`, `Class:GetClass(` or `Progress.Lang.Class:GetClass(` (the static method; `x:GetClass()` on an object is not one) | The form can create or find a class by a name that is known at run time | Every `USING` that nothing else uses |
| `DYNAMIC-CAST` with any second argument, literal or computed. The string rule reads only the words of a `USING`, not a class that the listing lacks, and the compiler's way to read the `USING`s for a run-time type name is not settled, so it is a doubt, as `DYNAMIC-NEW` is | `DYNAMIC-CAST can name a class by a type name` | Every `USING` that nothing else uses |
| `DYNAMIC-PROPERTY`. Its first argument is an object or, for a static property, a type name (`DYNAMIC-PROPERTY("Third", "P")`), and no token shows which | `DYNAMIC-PROPERTY can read a static property by a type name` | Every `USING` that nothing else uses |
| `CAST` with a second argument that is not a plain (dotted) name | `CAST has a type that is not a plain name` | Every `USING` that nothing else uses |
| An include that does not resolve, cannot be read, or is in a branch that is not taken, and a preprocessor problem | `an include did not resolve or could not be read`, `an include in a branch that is not taken may use it`, `the preprocessor reported a problem` | Every `USING` that nothing else uses |
| Includes that were not expanded (`preprocess` is off) | `includes were not expanded, so oxabl cannot read them` | Every `USING` that nothing else uses |
| A `{&name}` or `{1}` that touches a word, or stands after `AS`, `NEW`, `INHERITS`, `IMPLEMENTS`, `TYPE-OF` | `a name is made by a preprocessor reference` | Every `USING` that nothing else uses |
| A `{&name}` or `{1}` anywhere in an `&IF` branch that the preprocessor did not take, in the file or in an include (another `OPSYS`, `PROVERSION` or `DEFINED()` can take the branch, and an include can define the name as a class) | `a branch that is not taken uses a preprocessor reference` | Every `USING` that nothing else uses |
| A wildcard `USING pkg.*` that nothing listed uses, and a type name that the file writes and that no explicit import, no fully qualified listed, `Progress.Lang` or own class and no listed class of an earlier wildcard gives (see "Type names") | `` `name` is written and no explicit import or earlier wildcard gives it `` | Every wildcard that nothing listed uses |
| A `&GLOBAL-DEFINE` or `&SCOPED-DEFINE` in a branch that the preprocessor did not take | `a branch that is not taken defines a macro that can name a class` | Every wildcard that nothing listed uses |
| `USING ... .* FROM ASSEMBLY` | `oxabl cannot list the types of a .NET assembly` | That `USING` |
| `USING pkg.*` and the class listing is not whole, or lists no class of `pkg` | `the class listing is not complete`, `no class of the package is listed` | That `USING` |

A text that does not parse as written (a `{&name}` in a type position often does not) gets no action: `the file does not parse`. An include file gets none: `an include file has no USING of its own to organize`.

### Type names

The scan reads the places where a class name goes, in the raw text and in the expansion: after `AS`, `RETURNS` and `NEW` (also after `AS CLASS`), after `INHERITS` and `IMPLEMENTS` (a comma list), the second argument of `CAST` and `TYPE-OF`, the argument of `GET-CLASS(`, the return type of a `METHOD`, the type of a `VAR` statement, the names inside `<...>`, and the word before `:` or `::` that is not itself a member (`Name:Member`). It skips the data types and the words of a definition (`INTEGER`, `HANDLE`, `TEMP-TABLE`, `EXTENT`). A word before `:` is skipped when the file declares it (before `AS` or `LIKE`, after `DEFINE VARIABLE`, `BUFFER`, `PARAMETER`, `STREAM`, `QUERY`, `TEMP-TABLE`, `DATASET`, a widget or `PROPERTY`, or as the name of a `VAR`) and when it is a system handle. A declaration hides the word only where it is visible: inside the `PROCEDURE`, `FUNCTION`, `METHOD`, constructor, destructor, `CATCH` block, `ON` trigger or property accessor that holds it, or in the whole text when it stands outside every routine. A temp-table `FIELD` declares nothing, and a text that does not parse has no known scope, so it hides nothing. A dotted name before `:` is always read.

A name resolves without the wildcard when:

- it has no period and an explicit `USING` has it as its simple name (before or after the wildcard). The simple name of the class that the file declares does **not** resolve it;
- it has a period and it is a listed class, a `Progress.Lang` class or the class the file declares;
- or it is listed directly in the package of another wildcard of the file that comes **before** the wildcard that is judged. A later wildcard does not count, because the first match wins and the judged wildcard could hold a class of that name that the listing lacks.

A simple name that only the unnamed package, `Progress.Lang`, the package of the file or the class that the file declares gives does **not** resolve: a wildcard wins over the first two, so r-code `lib.util.Root` or `lib.util.Error` would change the meaning when the wildcard goes, and the compiler reads neither the package of the file nor the class that the file declares by its simple name, so a wildcard that holds `Foo` wins for `Foo` in `CLASS app.y.Foo`. So `AS Object` keeps the wildcard; `AS Progress.Lang.Object` does not.

A name that does not resolve keeps every wildcard that nothing listed uses. A `&GLOBAL-DEFINE` or `&SCOPED-DEFINE` in a branch that the preprocessor did not take keeps them too, because another set of definitions can take the branch and make the macro a class name. The rule reads too much: a word that is not a class (a database buffer before `:`, a property that a base class gives, a widget of a `.w` file) also keeps the wildcard. The residual risk is a class with the same simple name in two packages of which the listing knows one: the rule trusts the listing for a fully qualified name and for a name that an earlier wildcard lists, and a declared name that hides a word before `:` in its own routine is trusted to hide it there. The `USING` that organize adds has a second residual risk: oxabl lists only the include paths, and an explicit import wins over the unnamed package. A file that writes `NEW Third()` where r-code `Third` sits in the unnamed package outside the include paths, and where one listed class is `other.Third`, gets `USING other.Third.`, and `Third` then means that class. The listing does not record whether it covers the whole PROPATH, so oxabl cannot refuse this case.

### Which `USING` is added

A `USING` is added for each class that the rule `undefined-symbol` (LINT0001) reports as `NEW Name` with a simple name that no class of the search paths declares. This is the finding of the quick fix "Add `USING`" (`docs/design/quick-fixes.md`), and the class comes from the same function, `oxabl_pipeline::fix::using_for`: exactly one class has the simple name, no built-in class has it, no `USING` of the file already names a class of that name, and the class listing is whole. No `USING` is added while a wildcard of the file stays: it may hold the class as r-code that the listing lacks, and an explicit import wins over a wildcard (`no USING added for `Third`: the wildcard `lib.util.*` may supply it`). When it cannot say, the `USING` is not added and the log or the command line says why (`no USING added for `Order`: no single class has that name`). Nothing is added when an include did not resolve, because the include can import the same name. A class that is written only as `Name:Member`, or only in a type position (`AS Name`), is not added: today the rule reports a `NEW`. A later change of the rule widens this action with no change here.

### The guard

The edits are checked before any client sees them. They must change nothing but the block:

1. Each token that an edit replaces or deletes is a token of a `USING` statement that was read. The comments and the blanks of the block may go.
2. The tokens outside the edits are the same, and an edit does not join with a token next to it (`edits_keep_tokens`).
3. The block is read again from the new text. It holds exactly the imports that were planned.
4. The order is kept, judged against the original block: the wildcards in their relative order, the imports of one simple name in their relative order, and each import between the same two wildcards.

A check that fails is a defect: no action is offered, the log says so and `window/showMessage` warns the person. `oxabl fix` leaves the file as it is and, under `--check`, exits 3.

### The cost

The action runs the lint of the file once to find the classes that `NEW` needs. It runs on the request, and only when the client names the kind or a person asked for the list, as the other source actions do. The class listing is the session's listing that the quick fix waits for (1.5 s at most).

## Strip AppBuilder markup

The code is `oxabl_pipeline::appbuilder`. It is a lexical action. It reads the tokens, so a file that does not parse still gets it, and it needs no analysis. It is offered only for a file that has the markup. The title says what the person loses: `Strip AppBuilder markup (the file no longer opens in the AppBuilder)`. A `.w` file that relies on its `&ANALYZE` sections stops opening in the AppBuilder's design view after the action. A selection limits the action to the marker lines that it touches; the title then ends in `in selection`.

### What the AppBuilder writes, and what the action does

The AppBuilder wraps each section of a `.w` or `.p` file in an `&ANALYZE-SUSPEND` line and an `&ANALYZE-RESUME` line. The lexer reads an unknown `&` directive, so also these two, as a comment to the end of the line, and the compiler reads them as no code. The action removes only a marker, as a whole line, and keeps every other line. No section is removed: the content of a section is code that the program needs, or a comment that the AppBuilder reads and that may help a person.

| What the AppBuilder writes | The content | The action |
|---|---|---|
| `&ANALYZE-SUSPEND _VERSION-NUMBER ...` and `&ANALYZE-RESUME` | Nothing | Both lines go. |
| `&ANALYZE-SUSPEND _UIB-CODE-BLOCK _CUSTOM _DEFINITIONS`, `_CONTROL`, `_PROCEDURE`, `_FUNCTION`, `_MAIN-BLOCK`, `_DEFAULT-DISABLE`, `_DEFAULT-ENABLE`, `_INCLUDED-LIB` | Code: definitions, triggers, procedures, functions, the main block | The two marker lines go. The code stays. |
| `/* _UIB-CODE-BLOCK-END */` | A comment that closes a code block | The line goes. |
| `&ANALYZE-SUSPEND _UIB-PREPROCESSOR-BLOCK` and `/* _UIB-PREPROCESSOR-BLOCK-END */` | `&Scoped-define` and `&Global-define` lines: code | The marker lines go. The definitions stay. |
| `&ANALYZE-SUSPEND _CREATE-WINDOW` | `CREATE WINDOW`, `CREATE FRAME` and the widget code of the design window: code | The two marker lines go. The code stays. |
| `&ANALYZE-SUSPEND _RUN-TIME-ATTRIBUTES` | The attributes that the AppBuilder sets at run time: code | The two marker lines go. The code stays. |
| `&ANALYZE-SUSPEND _PROCEDURE-SETTINGS ... &ANALYZE-RESUME _END-PROCEDURE-SETTINGS` | A comment with the settings of the procedure | The marker lines go. The comment stays. |
| `&ANALYZE-SUSPEND _QUERY-BLOCK` | A comment with the query that the browse or query uses | The marker lines go. The comment stays. |
| `&ANALYZE-SUSPEND _XFTR "name" ...` and `/* _XFTR "name" ... */` | A wizard section: comment lines, and for a section that holds code, that code | The directive line, and a one-line `/* _XFTR ... */` comment, go. The rest stays. |
| `/* _UIB-CODE-BLOCK */` | A comment that names a block | The line goes. |

A marker line is a comment token that is alone on its line, and that the line above does not continue. The marker is `&ANALYZE-SUSPEND` or `&ANALYZE-RESUME` (any letter case), or a one-line block comment that holds only `_UIB-CODE-BLOCK`, `_UIB-CODE-BLOCK-END`, `_UIB-PREPROCESSOR-BLOCK`, `_UIB-PREPROCESSOR-BLOCK-END`, `_XFTR` or `_XFTR` and a word. The action does not touch:

- a marker in a string or in a longer comment (`/* _UIB-CODE-BLOCK-END and more */`);
- a marker that shares its line with code (`DISPLAY s. &ANALYZE-RESUME`) or with another comment;
- a marker line that a `~` continues, or that follows a line that ends in `~` (the marker is then part of that line's text, and the file is in a good state, not a defect).

### The guard and its limits

The guard of a keyword fix holds: the tokens that are not comments are the same after the action. In addition, each removed line holds comments and blanks only (`appbuilder::guard`). A removed line also moves the lines after it, so a message of the compiler and an XREF of the new file name other line numbers than those of the old file. The tokens are the same.

## The CLI

`oxabl fix` writes a file through a temporary file in the same directory and a rename, so a crash or a full disk leaves the old file whole. A symlink stays a link and its target is replaced, and the mode is kept. A hard link to the file keeps the old text. The new file belongs to the user who runs the command: the owner, the group and the ACLs of the old file are not copied. A file that the user cannot write is refused before anything is written, as for a write in place, because a rename does not look at the write bit of the file it replaces. A directory that the user cannot write is refused too. `oxabl format` writes the same way.

`oxabl fix` takes the four fixes together. It applies the AppBuilder markup first, the keyword fixes next and the `USING` block last, each step to the text that the step before made. A step that refuses leaves the whole file as it is. `--organize-usings` reads the include paths of `oxabl.toml` for the classes, so `--style`, which skips `oxabl.toml`, leaves it with no class listing: it sorts, and it keeps each wildcard and each `USING` that it cannot judge. The notes of the organize step (each `USING` that was kept and why, each class that was not added) go to stderr, one line for each, in every mode.

A file that the fixes refuse is left as it is. In write and `--stdout` mode the exit code does not change, as for `oxabl format`. Under `--check` a gate that skipped a file has not passed it: a tripped guard or an internal panic exits 3, and so does a file that does not parse, unless `--allow-unparsed` is set. A defect always exits 3. When a file would change and another could not be checked, the exit code is 3. A file that is encrypted is skipped with a message, as for `oxabl check`. `oxabl format --check` keeps its exit code 0 for a refused file.

## The guard

The candidate text is lexed again. Each token must have the kind of the token it replaces, a token that no edit touched must keep its text, and an edit must give the word it replaces in another letter case or in full. When any check fails, no action is offered and the log says so. This is stricter than the formatter's guard, which is made for layout changes: it also allows `END` to gain a type keyword.

## Adding a provider

A provider of quick fixes (`quickfix`, one for each diagnostic that carries a fix) and the other source actions (organize `USING`s, strip AppBuilder markup) follow the same steps:

1. Compute the edits in `oxabl_pipeline`, with a guard of their own, so that a client other than the language server can use them. Do not compute them in `oxabl_lsp`.
2. Add a provider to `PROVIDERS` in `oxabl_lsp/src/code_action.rs`. Its `kinds()` join `codeActionKinds` and the test of the capability.
3. A quick fix answers diagnostics: `QuickFixProvider` (`oxabl_lsp/src/quick_fix.rs`) reads the fixes that the server kept when it published the diagnostics of the buffer (`ActionContext::kept`). The fixes are for one version of the text, and a request for another version gets none, so it never waits for an analysis and never offers an edit for changed text.
4. Decide the `only` gate. A cheap action can answer an automatic request (`QuickFixProvider` does: it only reads kept fixes). A whole-file action keeps the gate above (`ActionContext::explicit`).

## Quick fixes

`QuickFixProvider` has the kind `quickfix`. It follows `diagnostics` in `[workspace.features]`, and the source actions follow `format`. The handler makes the raw unit only for a provider that needs it (`ActionProvider::needs_unit`). The model, the mapping from the expansion to the file and the first fixes are in `docs/design/quick-fixes.md`.
5. An edit must never touch an include file that other units include, or text that the preprocessor made. The edits of the actions above are in the raw text of the buffer, so they meet this rule by construction.
6. Add a black-box test in `crates/oxabl/tests/lsp_tests/code_actions_lsp.rs` and a CLI form, and break the code once to show that the test goes red.

## VS Code

Run an action from **Source Action...** in the editor context menu. To apply one on save, name its kind in `editor.codeActionsOnSave`:

```json
"editor.codeActionsOnSave": {
  "source.fixKeywordCase.oxabl": "explicit",
  "source.expandAbbreviations.oxabl": "explicit",
  "source.organizeImports": "explicit"
}
```

The extension needs no contribution for this: the kinds come from the server capability.

## Known limits

- Organize USINGs adds a class only for a `NEW` that no class of the search paths declares. A class that the file writes only in a type position or as `Name:Member` gets no `USING` from it.
- Organize USINGs reads the `USING` block at the top of the file. A `USING` after an include or a directive is left where it is.
- A name that the preprocessor makes from parts (`{&a}{&b}`) often makes the raw text not parse, and the action then gives nothing. A reference that parses and stands where a type goes keeps every `USING` that nothing else uses.
- Strip AppBuilder markup keeps the comments that the AppBuilder reads (`_PROCEDURE-SETTINGS`, `_QUERY-BLOCK`). They are plain comments after the markers are gone.

- A word that a file declares as a name stays as written everywhere, also where it is a keyword. A file with a variable `input` keeps `INPUT` of `DEFINE INPUT PARAMETER` as written. A field of a database table that the file does not declare is not protected.
- A declaration that the parser skipped and that has no `DEFINE`, `AS` or `LIKE` next to the name is not seen.
- A system handle written in the case of a class (`Session`) in a file with a `USING` stays as written, because it can be the class.

- A class of the same package needs no `USING`, so a file with no `USING` that names such a class like a built-in type (`AS Int`) has its `Int` expanded. No token shows the class. A file with a `USING`, or an include, keeps the word.
- A word that the parser does not accept as a type (`AS Variable`) makes the file a parse error, so it gets no source action. The class rules above protect the words the parser accepts and the formatter's token rules.

- A file that does not parse (also one that only parses after expansion) has no source action, as it has no formatting.
- A word that is only an abbreviation and that the parser interns as a name gets no fix. The parser interns some keywords as names (`avail` in `IF AVAIL x`, `desc` in `BY x DESC`), so these stay as written, in the case written. A reserved keyword and its abbreviations cannot be names in a program that compiles. A later change can use that fact once the compiler's rule is confirmed.
