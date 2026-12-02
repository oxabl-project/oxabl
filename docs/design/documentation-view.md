# The documentation view

The VS Code extension has a view of the Progress documentation. A person puts the cursor on a keyword, a built-in function, a handle attribute, a built-in class or one of its members and asks for its page. The view fetches the page, keeps it on the person's machine, and shows it beside the code. It also shows the table of contents as a tree, searches it, and opens the page of a compiler message.

## Rules that decide every case

The Progress Terms of Use forbid copying, distributing or publishing the documentation, and automatic ("robot", "spider", "page-scrape") access. So:

- **A request goes out only for what a person opens.** A page, a table of contents or a search that the person asked for. There is no prefetch, no crawl, no timer and no request at start. The tree and the hover read the cache and send nothing.
- **No Progress text in the repository, in the VSIX or in the binary.** A test fixture is synthetic. The extension ships no page, no title list, no message list and no page name of a member. The server answers with the name of a page; the page itself comes from the site, on request.
- **The cache is on the person's machine alone.** It is in the global storage of the extension. Nothing uploads it, and the remote build cache never sees it.
- **The `User-Agent` names the extension and its version** (`oxabl-vscode/0.16.0`), with no personal data. The request carries `Accept: application/json`, as the site's own client sends it.

A review of a change that touches this view checks these four rules first. The old code that already holds Progress-derived data (`resources/abl_keyword_index.json` and the tables that `oxabl_codegen` makes from the documentation) is outside this view and is not changed by it.

## The API

The same JSON API that the site's own pages use. Two endpoints, both `GET`:

| Purpose | URL | Answer |
| --- | --- | --- |
| Table of contents of a bundle | `https://docs-be.progress.com/api/bundle/<bundle>/toc?language=enus` | A list of `{ title, url, childEntries[] }` |
| A page | `https://docs-be.progress.com/bundle/<bundle>/page/<file>.html` | `{ html, ... }` |

The extension reads `title`, `url` and `childEntries` of the table, and `html` of a page. A page the bundle does not have gives HTTP 404, or a body with `error_code: 404`; both mean "this version has no such page". The view builds the URL of a page itself from the bundle and the file name: it never follows the host of a URL in a table.

### Bundles by version

| Version | ABL Reference | API reference (`OpenEdge.*` classes) |
| --- | --- | --- |
| 12.2 | `openedge-abl-reference-122` | none |
| 12.8 | `openedge-abl-reference-128` | `openedge-abl-api-reference-128` |
| 13 (the latest bundle) | `abl-reference` | `openedge-abl-api-reference` |

The table is `DOC_VERSIONS` in `clients/vscode/src/docsModel.ts`. The names were found by asking the table endpoint of a bundle name: a name the API does not know answers `{"error_code":404}`. A bundle for another version (`-130`, `-131`, an API reference for 12.2) is not served at the time of writing, so the table has no row for it.

## Which version

1. The command **oxabl: Switch Documentation Version** chooses a version for the window.
2. Else the setting `oxabl.docs.version`, when it names a version.
3. Else `proversion` of `[workspace.preprocessor]` in the nearest `oxabl.toml` of the active file (`docsConfig.ts`, read as `keywordCaseOf` reads its key). A version with no bundle of its own gets the newest bundle at or below it, or the oldest bundle when it is older than all of them, and the view says so. Every 13.x release gets the latest bundle.
4. Else the latest bundle, with a note that no `PROVERSION` is set.

The build environment (`oxabl build --print-config`) is not read: it needs a binary and a project, and `PROVERSION` in `oxabl.toml` is the one that the preprocessor uses.

A page that the version does not have shows a page that says so, with a button for each other version, nearest first. A click is a request for that page of that bundle. The buttons name the bundle of the kind of the page (`offerActions`): for a class of the API reference in a version with no API bundle, they name the API bundles of the other versions.

A link in a page to a page of another version's bundle opens that page and shows that version's name in the notes. It never changes the version of the window: only the command above does, so the search, the tree, the hover and the next open of a name keep the version of the project.

## The name at the cursor

The command **oxabl: Open Documentation at Cursor** (`Shift+F1` in an ABL editor; `F1` is the Command Palette) sends `oxabl/docEntry` with the cursor position. The server answers from its analysis of the name, not from the word under the cursor:

```json
{ "kind": "function", "title": "ACCUM function", "bundle": "reference", "page": "ACCUM-function.html", "member": null }
```

`kind` is `statement`, `function`, `system-handle`, `attribute`, `method`, `class` or `member`. `bundle` is `reference` or `api-reference`: the extension turns it into the bundle of the chosen version. A member of a built-in class has the page of its class and `member: { name, kind }`.

| Name | How the server finds the page |
| --- | --- |
| A statement keyword | The longest documented statement whose head holds the token, as hover finds it (`Navigation::statement_doc`) |
| A built-in function | The call that the resolver reads as the built-in, under the rules of hover: a name that a routine of the workspace may hide has no page unless it is a reserved word (`builtin_function_doc`) |
| A system handle | The name of the system handle symbol |
| An attribute or method after `:` | The table of handle attributes and methods by name; a `(` after the name picks the method when both exist. A name that the workspace's own class declares has no page (`member_resolves`). A receiver that is a variable declared with a class type, found or not (`declares_class`: the type is a class, or `Unknown` because the class is not on the include path), is an object and never a handle, so its members that do not resolve have no page either |
| A built-in class | The type name resolved through the `USING` imports of the file (`Navigation::builtin_type_at`) |
| A member of a built-in class | The class of the variable or type name before the `:`, then the member on the surface of that class and its supertypes (`builtin_surface`); the page is the page of the class that declares it |

A name that is none of these answers `null`, and the extension says so.

The pages of members are not in the data. The extension reads the page of the class (the person asked for the member, so this is part of the request) and takes the link whose text is the member's name and whose page is of the kind of the member (`-method`, `-property`, `-event`). When the class page has no such link, the view shows the class page with a note.

## Compiler message numbers

A message from the compiler shows in the Problems panel with its number: `FAKE-FAIL (1234)`. A quick fix on that problem, **Open the documentation for message 1234**, opens the page.

**Where Progress documents the messages.** The ABL Reference bundles and the API reference bundles hold no message descriptions. They document statements, functions, handles and classes. The messages are in a separate manual of Progress, "OpenEdge Messages", and the API does not serve a bundle of it under any name that was tried (`openedge-messages` with and without a version, `-reference` forms, `abl-messages`: all `404`). The public site's address for a search is a single-page application, which a request cannot read. So the view has no description for a number.

What the quick fix does instead is what the issue allows: it searches the table of contents of the version for the number, as a word. One hit opens, several give a list, and none shows a page that says the table has no entry for the number and offers the search box. When Progress serves messages through the API, the change is one more bundle in `DOC_VERSIONS` and the search finds the numbers in its table with no other change.

A diagnostic code cannot be a command link: VS Code does not run a command from a marker's code link. So the way from the Problems panel is the quick fix.

## Search and the tree

The tree reads the cached table of contents of the version and sends nothing. With no cached table it shows a welcome text with a button: **Load the table of contents**. The search and the message command ask for the tables of the version's bundles when they are not cached (one request for each bundle, at most two), because the person asked for a search.

The index is built on the person's machine from the titles of the table (`docsSearch.ts`):

- A title is split into words (letters, digits, and `.`, `-`, `_` inside a word).
- A query word matches by, in order of score: the whole word, a prefix of a word (this is how an abbreviation such as `def` finds `DEFINE`), the word inside a longer word (`string` in `substring`), and, when nothing else matched, a typo: one edit (a missing, extra or wrong letter, or two letters swapped) for a word of 4 to 7 letters, two edits for a word of 8 or more. A number matches exactly.
- Every word of the query must match. A title equal to the query, or that starts with it, ranks first; a shorter title ranks before a longer one.

The index holds titles and file names only. It is built when a table is loaded and is not stored: the table in the cache is. A test counts the work of a query on an index of 20,000 entries and about 12,000 words (`SearchIndex.lastCost`: the words it looks at and the edit distances it runs) and bounds it, with no clock: a query looks at each word at most twice, and runs an edit distance only when nothing else matched.

The index has no keyword data of oxabl's own: the table of contents already holds a title for each keyword, class and member, and an abbreviation is a prefix.

## The cache

The cache is below `<global storage>/docs/<bundle>/`: `toc.json` and `pages/<file>.json`. An entry is `{ fetchedAt, body }`, where `body` is the page `html` or the table as the extension reads it (title, page and children), not the raw answer.

- **Age limit.** `oxabl.docs.cacheDays` (default 30). An entry older than that is requested again when the person opens it. The age is the time of the fetch; reads never renew it.
- **Size limit.** 64 MiB and 4,000 files. A write that passes a limit removes the oldest files first. A page or table that is larger than the limit of one answer (8 MiB for a page, 32 MiB for a table) is not stored.
- **Clear.** **oxabl: Clear the Documentation Cache** removes the directory.
- **A damaged file** is a miss: a file that does not parse, or a table whose nodes lack a title, a list of children or a page that is a string (`validToc`). An answer that does not parse is never stored.
- **A write that fails** (the disk is full, the directory was cleared during the request) is logged; the answer that was fetched is still shown. A long page name is cut and given a hash in its file name, so the name stays inside the limit of a file name.
- **Offline.** A request that does not reach the site, or times out, is "offline". With a cached copy of any age, the view shows it with the date of the fetch. With none, it says that the view is offline and keeps the link to the website. An HTTP error shows a cached copy with another note, or the error.

The hover reads the cache too (`docsHover.ts`, `describeFromCache`): it shows the first sentence of a page that is already there, from the cache of the version of the hovered document's project, and never asks. `oxabl.docs.hover` turns it off. See "Hover" in `docs/design/navigation.md`.

## The page

The webview holds the page text of the site. The page is not trusted, and two layers keep it from running code:

1. **The sanitizer** (`docsHtml.ts`, `sanitizePage`) writes only the tags and the attributes of an allow list. A script, a style, a frame, an object, an SVG, a form and the like go with their content; any other unknown tag goes and its text stays. Event handlers, `style` and `javascript:` addresses are never written. An `id` gets the prefix `doc-`, and a class name that starts with `ox-` (the view's own classes) is dropped. Unbalanced tags are closed.
2. **The content security policy** of the document: `default-src 'none'; style-src 'nonce-N'; script-src 'nonce-N'; img-src data:; form-action 'none'; base-uri 'none'`. The one script that runs is the extension's own, with the nonce of the document. Images are not loaded.

A link of the page becomes `href="#"` with data: a link to a documentation page (an address of the documentation hosts with the path `/bundle/<bundle>/page/<file>`) opens in the view, in the bundle that it names; another `http` or `https` address opens in the browser; any other scheme is dropped. The webview posts a message and the extension checks it again (bundle and page names, `http` or `https`) before it acts. The colours are the theme's (`--vscode-*` variables).

## Test hook

`OXABL_DOCS_API_URL` replaces the API host with a loopback address, as `OXABL_UPDATE_API_URL` does for the release API; any other host is ignored with a log line. The end-to-end scenarios set it to a closed port by default, so no scenario reaches the site.

## Tests

- `clients/vscode/src/docs*.test.ts` run against a local stub server (`docsStub.ts`, synthetic pages): the tree, a page, the cache (a second open sends no request, also from a new service), the age limit, offline with and without a cached page, a page the version lacks, the request headers, no request from the cache readers (also for the hover description, with the cache filled by the stub and a count of requests), the cache size limit, a damaged answer, a damaged cached table, a cache that cannot be written, a long page name, the choice of a version, the offers for a missing page, the search (typos, prefixes, numbers, the bound on the work of a query), and the sanitizer with a hostile page and a random-text sweep.
- `crates/oxabl/tests/lsp_tests/doc_entry_lsp.rs` asks `oxabl/docEntry` of a real `oxabl lsp` for each kind of name, and for names that must give no page (a member of the workspace's class, or of a class that is not found, with the name of a handle attribute).
- The scenario `docs-view` of `clients/vscode/test/e2e` runs the command in a real VS Code against a fake API: the right pages are asked for, a second open sends no request, the page's script does not run, and the quick fix of a compiler message asks for the table and opens the page of its number.

## Not in this change

- The count of uses of a built-in in the workspace, with a link to the list. The references machinery has no referent for a built-in keyword.
- The doc comments of a class of the workspace (#450).
- A description of a message number, until the API serves one.
