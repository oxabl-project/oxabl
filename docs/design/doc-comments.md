# Doc comments in the editor

The editor shows the doc comments that `oxabl doc --json` reads. `api-model.md`, "Doc comments", says which comment belongs to which declaration and how its tags and links are read. This page says what the editor adds. There is one reader and one set of rules.

## The reader

The reader stays in `oxabl_apimodel`, and `oxabl_pipeline` depends on that crate. There is no cycle: `oxabl_apimodel` must not depend on `oxabl_pipeline` (`cargo xtask ci check`), and the umbrella crate already depends on both.

`oxabl_apimodel` has one public reader of the doc of one declaration. It takes a text, its tokens, its tree and the origin of its bytes (which file holds an offset, and whether a preprocessor directive stands between two offsets). The model builder and the editor call the same functions.

## When a comment is read

A comment is read on a request, for one declaration at a time. `check` reads a comment only for the rule `deprecated-use`, when it is on, and the facts of a file keep no comment.

A declaration of the open unit is read from the tokens and the tree that the unit already has, so no comment of a revision is lexed again. A declaration of another file is read from that file as the model reads it: as written, or expanded when it has a preprocessor reference. An open, unsaved buffer counts, because the reader takes the file system of the request.

## The browser

`Navigation::hover` adds no doc. The daemon asks for the doc with a call of its own and adds it, as it adds database effects. `oxabl_wasm` does not make that call, so the linker drops the reader and pulldown-cmark. The `wasm` size budget fails when something that the browser calls reaches them: one parse of a comment links about 210 KB. So `first_enum`, which hover calls, parses no comment. The bundle grows by 20 KB (0.2%, 0.3% with gzip), which is the code that hover, navigation and the rule list share with the browser. The browser playground shows no doc.

## Rendering

The body of a doc is Markdown that anyone could have written. The editor does not pass it on: it parses it and writes it again from the parts that it allows (paragraphs, headings, lists, emphasis, code). All other text is escaped, so no raw HTML and no link of the comment reaches the client. A client that takes only plain text (its `hover.contentFormat` has no `markdown`) gets the whole hover as plain text; an `https:` link keeps its address.

The order is: deprecation, body, parameters, return value, throws, see also. A doc shows at most 6000 characters of the comment. A longer doc ends with "The comment is cut here." A comment of more than 64 KiB is not read, and the editor says so.

A link `[Name]` or `{@link name}` is a link to a `file:` place only when the rules of `api-model.md`, "Links and findings", give it a target. Else it is text. A link to a member that its type does not have is text too. The place is the `file:` URI of the declaring file with `#L<line>`. The path is the one of the analysis, so on a mapped Windows drive it is the network path. The editor reads only the types that the links of a shown doc ask for.

## Where a doc shows

| Request | Doc |
| --- | --- |
| Hover | Of a declaration and of each use, after the text that hover has. A `RUN` with a literal name shows the header of the program. |
| `completionItem/resolve` | Of the item. The list request reads no comment. |
| Signature help | Of the routine and of each parameter. |

A method or property with no doc of its own that overrides a member of a base class, or implements a member of an interface, shows the doc of the nearest such member that has one, and names its type. "Nearest" reads the supertypes level by level, the base class before the interfaces. A method is in the place of another when both have the same parameters (`oxabl_index::hierarchy::same_signature`); of overloads that oxabl cannot tell apart it takes none. A `PRIVATE` or `STATIC` member takes no doc and gives none. A member with a doc of its own shows only that. A use shows the docs of each overload of the name that has one, and takes from a base only when none has.

A parameter with no comment of its own shows the text of the `@param` of its routine.

A use of a value of a user `ENUM` (`Color:Red`) has no hover, because navigation does not resolve it. The value shows its doc on its declaration.

Built-in names keep what they have.

## Completion

The list holds no doc. `completionItem/resolve` adds the doc after the text that it has, for a symbol of the unit, a member of a workspace class, a workspace class and a program or include file. The doc is added in the daemon, so the browser bundle does not hold the reader. A client that does not list `markdown` in `completionItem.documentationFormat` gets plain text.

A member with no doc of its own shows that of a supertype, as on hover ("Where a doc shows"). Such a doc does not mark the item as deprecated.

An item is marked as deprecated on resolve only: a mark in the list would read a comment for each of up to 200 items, from as many files. The mark is the tag `Deprecated`, or the `deprecated` property for a client with no tag support. A name with more than one declaration is marked only when each of them is deprecated.

## Signature help

Each signature adds the doc of its routine after the text that it has, for a routine that a file declares: a function, a method, a constructor, an internal procedure and the program of a `RUN`. A built-in keeps what it has. Each parameter shows its own comment or the `@param` of its routine, else the `@param` of the doc that the routine shows, which can be that of a supertype. An include in a parameter list has no doc.

The docs are read after the signatures are built, by a call that only the daemon makes. So inlay hints read no comment and the browser bundle does not hold the reader. Of the methods or constructors of one name in another file, a signature takes the doc of the one whose signature reads the same. A client that does not list `markdown` in `signatureInformation.documentationFormat` gets plain text.

## Deprecation

`@deprecated` and `@Deprecated` are read as `api-model.md` says.

A semantic token has the modifier `deprecated` on a use of a deprecated declaration. A declaration itself does not have it. A name with more than one declaration is deprecated only when each of them says so.

A comment is read only of a text that holds the word `deprecated`, in any case (a file that has an include can have the word in the include). A unit that does not hold the word and names no other file is not looked at again after one scan of its text. The comments of other files are read from the open buffers when a file is open. The server records those files, so a change to one asks the client for the tokens again.

The cost on a procedure file of 10,000 lines (`semantic_tokens_bench`): with no `@deprecated`, about 0.2 ms for a request of 1.3 ms; with one, about 7 ms, because each of about 5,000 declarations is looked up. A request after an edit also analyses the file (4 to 6 ms).

## The rule `deprecated-use`

The lint rule `deprecated-use` (DP001, group `deprecation`) reports a use of a deprecated declaration, with the version and the text of the tag. The language server adds the diagnostic tag `Deprecated`. The rule is off by default and in no group that is on by default, so a run that does not name it reads no comment for it.

It judges the same uses as the semantic tokens, by the same code. A call is one finding, at the name. A use of a member inside its class is no finding, and neither is a use in a declaration or a program that is itself deprecated.

A client of the pipeline asks for the reader (`LintPipeline::with_doc_comments`). The browser build does not, so the rule reports nothing there. When the rule runs, it analyses the file a second time, with the sites that navigation records.

The handles of a run that owns its index share the set of the files that say nothing of deprecation, so `check` reads each of them once for each thread, not once for each root. A run with a supplied index keeps no such set, because it sees edits. On the generated `medium` workspace, which has no `@deprecated`, `check -j 1` takes 15.3 G instructions with the rule off and 39.3 G with it on (68.2 G with no set). The second analysis is 11 G of that.

The editor reads the other files from disk, as it does for every diagnostic, and an include in a selected context reads them through the open buffers. The server records each file that it read a comment of, so a change of only a comment computes the diagnostics again.

## Not part of this

A docs site, new tags, and a writer of missing comments.
