# Code actions

The language server answers `textDocument/codeAction`. It sets `codeActionProvider` to the kinds that its providers own. The VS Code extension needs no provider code: `vscode-languageclient` registers the provider from the server capability.

The first actions are two source actions. Each one rewrites the whole file, or a selection of it, to the style of the project:

| Kind | Title | What it does |
|---|---|---|
| `source.fixKeywordCase.oxabl` | Fix keyword case | Writes every keyword in the letter case of `keyword_case` in `[workspace.style]`. |
| `source.expandAbbreviations.oxabl` | Expand keyword abbreviations | Writes each abbreviated keyword in full (`DEF VAR` to `DEFINE VARIABLE`, `INT` to `INTEGER`), in the letter case of `keyword_case`, or of the word it replaces under `Preserve`. |

`oxabl fix --keyword-case` and `oxabl fix --expand-abbreviations` apply the same edits to files, so CI can use them.

## Layers

```
oxabl_formatter::keyword_fix   the edits, and the guard that checks them
oxabl_pipeline::SourceAction   the kinds and titles; FormatPipeline::source_action_edits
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

A client asks for code actions at each cursor move, to show a light bulb. A source action costs one parse of the whole file, so the server computes it only when the client names its kind (`context.only`: the source action menu and `editor.codeActionsOnSave` of VS Code set it), or when `triggerKind` is `Invoked` or absent. An automatic request with no `only` gets none.

## Selection

A range is a selection when it is not empty and does not cover the whole file. The action then holds only the edits of the keywords that overlap the range, and its title ends in "in selection". An empty range (a cursor) and a range over the whole file give the whole-file action. A keyword that the range touches only in part is touched.

## What a keyword fix touches

The rules are in `oxabl_formatter/src/keyword_fix.rs`. In short:

- A token the lexer classed as a keyword, that the formatter's own name rules (`keywords::name_uses`) do not take for a name. The formatter's keyword pass (`oxabl format` with a `keyword_case`, or `keyword_abbreviation = "AbbreviateNothing"`) reads the same rules, so a rule below holds there too.
- Never an identifier, literal or comment, an include or macro reference, or a token of a preprocessor directive line (`&SCOPED-DEFINE`, `&GLOBAL-DEFINE`, `&UNDEFINE`, `&MESSAGE`, the condition of `&IF` and `&ELSEIF`). The text of an `&IF` branch is raw text of the file, so a keyword in a branch that is not compiled is fixed too.
- Never a word of a file name. The compiler finds a file by its spelling (on UNIX the lookup is case-sensitive), and an unquoted name is lexed as several words, so `RUN src/init.p` would become `RUN src/INITIAL.p` and run another program. A run of tokens with no whitespace between them that holds a `/` or a `\` is one file name, unless it holds an operator or a parenthesis and no file-taking word comes before it (`a/int(a)` is a division). So is a run that holds a `.` between two word characters after a word that takes a file name (`RUN`, `COMPILE`, `INPUT FROM`, `OUTPUT TO`, `THROUGH`, `FILE`, the `OS-` file statements), and so is the first word after such a word, with no period or slash (`INPUT FROM init.`, `RUN init.`), unless it is a keyword that takes the place of a file (`TERMINAL`, `VALUE`, `PRINTER`, `OS-DIR`, `CLIPBOARD`). The words between `INPUT` or `OUTPUT` and `FROM` or `TO` can be a named stream (`INPUT STREAM s FROM init.txt`). `OS-COPY`, `OS-RENAME` and `OS-APPEND` take two file names. A period between two names (`b.Class`) is a field, not a file.
- Never a class name. The compiler finds a class by its file name, so `AS Variable` is the class `Variable.cls` and `AS VARIABLE` is an error (a class shadows a keyword). The words that are class names: the operand of `NEW`, the type of `CAST` and `TYPE-OF`, the word before a `:` that a member follows (`Format:Instance`, except a system handle such as `SESSION`; `Session:Instance()` is a class when the file has or may have a `USING`), and a word after `AS` or `RETURNS`, or the return type in a method header (`METHOD PUBLIC Foo Bar()`), that is not a built-in data type. An abbreviation of a built-in type that is written in the case of a class (`Log`, `Int`, `Char`) is a class when the file has a `USING` statement, or an include reference that can bring one. `int`, `INT`, `integer` and `Integer` stay keywords. A class of the same package needs no `USING`: for such a file, a class named like a built-in type (`Int`) is a limit that no token can show. The rules are in `oxabl_formatter/src/name_rules.rs`.
- Never a member after `:` or `::`: not recased and not expanded (`o:Init()` stays, `JsonObject:Add` is not `:ADD`). A built-in attribute (`h:Label`) cannot be told from a user member by its tokens, so it keeps its spelling too.
- Never a declared name. A variable, a field, a parameter, a buffer, a temp-table, a stream, a frame, a procedure, a function, a method, a property or a label can be spelled like a keyword (`DEFINE VARIABLE procedure AS CHARACTER`), and the compiler keeps the spelling of such a name at run time (a widget name, a default label). The names come from the tree (the parser records the name of each declaration) and from the tokens (the word after the object of a `DEFINE`, and a word before `AS` or `LIKE`, for a statement that the parser skipped). Every word with the spelling of a declared name stays as written in the whole file, at the declaration, at each use, and where it is a keyword (`procedure p1:` in a file with a variable `procedure`): no token tells the two apart, so the rule fails closed. The rule is in `oxabl_formatter/src/declared.rs`.
- Never an expansion of `VAR`, the statement of its own (`VAR CHARACTER c.`, OpenEdge 11.7 and later). The lexer reads `var` as `VARIABLE`, but `VARIABLE CHARACTER c.` is a compile error. `var` is the abbreviation only when `DEFINE`, and nothing but modifiers and macro references, comes before it (`DEF VAR`, `DEFINE NEW SHARED VAR`); every other `var` keeps its spelling, in the case fix too. The rule is `var_statements` in `oxabl_formatter/src/name_rules.rs`. The same scan of the keyword index finds the spellings that are a keyword of their own and also abbreviate an expandable one: `asc`, `desc`, `disp`, `term`, `int`, `log` and `var`. Only `var` is a statement; `asc(x)`, `int(x)` and `log(x)` are functions, and a name such as `term` has the rules above.
- A word that touches a macro reference (`DEF{&x}`) is part of a longer word after expansion, so it is left alone.
- A word that is only an abbreviation of a keyword (spelled differently from the full keyword) may be a name instead (`term`, `init`), or a function with another meaning (`LOG(x)` is not `LOGICAL(x)`). It is respelled only when the file parses without error, the parser did not take the same word for a name anywhere in the file, the parser reads a member (`customer.term`, `h:persist`) as a name, so that word is left alone by the previous rule, and it is not in a statement or statement tail that the parser skipped without modelling. The data type after `AS` or `RETURNS` is the exception to the name rule: `AS INT` is a keyword, whatever `int(x)` is elsewhere. A letter case treats a word before `(` as a function and recases it.
- The set of expandable keywords is the generated `canonical_keyword` (`oxabl_formatter/src/keyword_spelling.rs`), which the formatter's `keyword_abbreviation = "AbbreviateNothing"` also uses. It holds the single-word keywords with a documented minimum abbreviation.

## The CLI

`oxabl fix` writes a file through a temporary file in the same directory and a rename, so a crash or a full disk leaves the old file whole. A symlink stays a link and its target is replaced, and the mode is kept. A hard link to the file keeps the old text. The new file belongs to the user who runs the command: the owner, the group and the ACLs of the old file are not copied. A file that the user cannot write is refused before anything is written, as for a write in place, because a rename does not look at the write bit of the file it replaces. A directory that the user cannot write is refused too. `oxabl format` writes the same way.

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
6. Add a black-box test in `crates/oxabl/tests/code_actions_lsp.rs` and a CLI form, and break the code once to show that the test goes red.

## VS Code

Run an action from **Source Action...** in the editor context menu. To apply one on save, name its kind in `editor.codeActionsOnSave`:

```json
"editor.codeActionsOnSave": {
  "source.fixKeywordCase.oxabl": "explicit",
  "source.expandAbbreviations.oxabl": "explicit"
}
```

The extension needs no contribution for this: the kinds come from the server capability.

## Known limits

- A word that a file declares as a name stays as written everywhere, also where it is a keyword. A file with a variable `input` keeps `INPUT` of `DEFINE INPUT PARAMETER` as written. A field of a database table that the file does not declare is not protected.
- A declaration that the parser skipped and that has no `DEFINE`, `AS` or `LIKE` next to the name is not seen.
- A system handle written in the case of a class (`Session`) in a file with a `USING` stays as written, because it can be the class.

- A class of the same package needs no `USING`, so a file with no `USING` that names such a class like a built-in type (`AS Int`) has its `Int` expanded. No token shows the class. A file with a `USING`, or an include, keeps the word.
- A word that the parser does not accept as a type (`AS Variable`) makes the file a parse error, so it gets no source action. The class rules above protect the words the parser accepts and the formatter's token rules.

- A file that does not parse (also one that only parses after expansion) has no source action, as it has no formatting.
- A word that is only an abbreviation and that the parser interns as a name gets no fix. The parser interns some keywords as names (`avail` in `IF AVAIL x`, `desc` in `BY x DESC`), so these stay as written, in the case written. A reserved keyword and its abbreviations cannot be names in a program that compiles. A later change can use that fact once the compiler's rule is confirmed.
