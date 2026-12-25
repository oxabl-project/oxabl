# The documentation view

The VS Code extension has a view of the Progress documentation. A person puts the cursor on a keyword, a built-in function, a handle attribute, a built-in class or one of its members and asks for its page. The view fetches the page, keeps it on the person's machine, and shows it beside the code. It also shows the table of contents as a tree and searches it.

## Rules that decide every case

The Progress Terms of Use forbid copying, distributing or publishing the documentation, and automatic ("robot", "spider", "page-scrape") access. So:

- **A request goes out only for what a person opens.** A page with its images, a table of contents or a search that the person asked for. There is no prefetch, no crawl, no timer and no request at start. The tree and the hover read the cache and send nothing.
- **No Progress text in the repository, in the VSIX or in the binary.** A test fixture is synthetic. The extension ships no page, no title list, no message list and no page name of a member. The server answers with the name of a page; the page itself comes from the site, on request.
- **The cache is on the person's machine alone.** It is in the global storage of the extension. Nothing uploads it, and the remote build cache never sees it.
- **The `User-Agent` names the extension and its version** (`oxabl-vscode/0.16.0`), with no personal data. The request carries `Accept: application/json`, as the site's own client sends it (the request of an image names the image types).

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
| A member of a built-in class | The class of the variable or type name before the `:`, then the member on the surface of that class and its supertypes (`Catalog::members_named` and the shared tails); the page is the page of the class that declares it |

A name that is none of these answers `null`, and the extension says so.

The pages of members are not in the data. The extension reads the page of the class (the person asked for the member, so this is part of the request) and takes the link whose text is the member's name and whose page is of the kind of the member (`-method`, `-property`, `-event`). When the class page has no such link, the view shows the class page with a note.

## Compiler messages

Compiler messages show in the Problems panel with their number. The documentation view does not look a number up: Progress documents the messages in a separate "OpenEdge Messages" manual, and the documentation API does not serve it. A search of the table of contents would find no message page, so the view offers no command or quick fix for one.

## Search and the tree

The tree reads the cached table of contents of the version and sends nothing. With no cached table it shows a welcome text with a button: **Load the table of contents**. The search asks for the tables of the version's bundles when they are not cached (one request for each bundle, at most two), because the person asked for a search.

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
2. **The content security policy** of the document: `default-src 'none'; style-src 'nonce-N'; script-src 'nonce-N'; img-src data:; form-action 'none'; base-uri 'none'`. The one script that runs is the extension's own, with the nonce of the document. No image is loaded from an address: the extension sends the bytes ("Images" below).

A link of the page becomes `href="#"` with data: a link to a documentation page (an address of the documentation hosts with the path `/bundle/<bundle>/page/<file>`) opens in the view, in the bundle that it names; another `http` or `https` address opens in the browser; any other scheme is dropped. The webview posts a message and the extension checks it again (bundle and page names, `http` or `https`) before it acts. The colours are the theme's (`--vscode-*` variables).

## Images

A page shows its images. The issue is #835.

### What the site serves

A look at the site by hand (18 pages and 24 images of the ABL Reference):

- A page names an image with `<img class="image" src="https://docs-be.progress.com/bundle/<bundle>/page/<name>.gif?_LANG=enus" />`: an absolute URL on the API host, in the bundle of the page (the same form in the bundles of 12.2, 12.8 and 13), with no `alt`, `width` or `height`.
- All 24 images are opaque GIF screenshots of widgets, 1 to 10 KiB each (88 KiB in total), at most 722 by 482 pixels. A page of the sample has at most two.
- The answer has `Content-Type: image/gif` and no `Content-Length` (it is chunked), and no redirect.

### Requests

- The images of a page belong to the page that a person opens. They are asked for when that page is shown in the panel, and at no other time: the tree, the hover, the search and the member lookup ask for none.
- The only origin is the API's (`https://docs-be.progress.com`, or the loopback address of the test hook). The extension reads the `src` of a page against the address of the page and accepts it only when the result is `https://docs-be.progress.com/bundle/<bundle>/page/<name>` (or the same path on the test hook's address) and `<name>` ends in `.gif`, `.png`, `.jpg`, `.jpeg` or `.webp`. It builds the request from the bundle and the name, with `?_LANG=enus`, as it does for a page: it never follows the host or the query of the page. A `src` with a `..` segment, another scheme (`http:`, `file:`, `data:`) or another host asks for nothing.
- A redirect is followed only to the same origin.
- The request carries the `User-Agent` of the extension and `Accept: image/gif, image/png, image/jpeg, image/webp`.

### Types and limits

An image from a page is untrusted input. The shown types are GIF, PNG, JPEG and WebP. The answer must say one of them in `Content-Type`, and the first bytes must be one of them; the bytes decide the type. **SVG is not shown.** The site serves none in the sample, an SVG is a document that can hold scripts and links to other files, and the sniffing and the limits below would need an XML reader.

| Limit | Value |
| --- | --- |
| Bytes of one image | 2 MiB |
| Size of one image in pixels, each frame | 8,192 on a side and 16,777,216 in all, so that a small file cannot fill the memory of the view |
| Images asked for by one page | the first 50 |
| Bytes of all images of one page | 16 MiB; after the first image that does not fit, no more are asked for |
| Requests at once | 4 |
| Time for one image | 30 seconds, from the request to the last byte |

### What the person sees

The page shows at once. Each image is a box with its alternative text, of the size that `width` and `height` of the page give, when they give one. The images come in one by one. A box that gets no image keeps the alternative text and says why: it is offline, it could not be loaded, it is too large, its type is not shown, the view does not load its address, the page has too many images, or the images are turned off. **Website** in the bar opens the page on the site.

Closing the panel and opening another page stop the requests: the ones that wait are never sent, and the ones that run are cut.

A click on an image, or Enter or Space when it has the focus, opens it at its own size in a dialog inside the view (`<dialog>`, so Escape closes it and the focus goes back). An image inside a link stays a part of the link. The images have a white background, so that a transparent pixel of a light drawing does not vanish on a dark theme. The focus and the box have borders of the theme (`--vscode-focusBorder`, `--vscode-contrastBorder`), so a high contrast theme shows them.

The setting `oxabl.docs.images` (default on) turns images off: the view then asks for none and shows none, also from the cache. A change writes the open page again.

### Into the webview

The extension sends each image to the webview as a `data:` URL in a message, after the webview said that it is ready. The content security policy stays as it is (`img-src data:`, no remote source). `asWebviewUri` is not used: it would let the webview read files of the cache directory, and an image that the cache cannot write would need a second way.

### Compression

The webview re-encodes a GIF or a PNG that has one frame as lossless WebP with a canvas (`toDataURL("image/webp", 1)`), and posts it back. The extension stores it instead of the original when it is smaller, is a WebP of one frame and has the same size in pixels. Over the sample, the canvas of Chromium gives 56 KiB for 88 KiB (36% less), with the same pixels. Lossy WebP is larger than the GIF for these screenshots. No native dependency and no package is needed. JPEG, WebP and animated images are stored as they are.

### The cache of images

An image is a file `<bundle>/images/<SHA-256 of bundle and name>` below the cache directory: one line of JSON (the time of the fetch, the type, the length and the SHA-256 of the bytes) and then the bytes. It is written to a temporary file and renamed. A file whose line does not parse or whose length or hash differ is a miss: it is asked for again and never shown. The age limit, the size limit (the oldest files go first) and **Clear the Documentation Cache** hold for images as for pages. A second page that shows the same image sends no request. An image older than the age limit is asked for again; when that fails, the old copy is shown.

## Test hook

`OXABL_DOCS_API_URL` replaces the API host with a loopback address, as `OXABL_UPDATE_API_URL` does for the release API; any other host is ignored with a log line. The end-to-end scenarios set it to a closed port by default, so no scenario reaches the site.

## Tests

- `clients/vscode/src/docs*.test.ts` run against a local stub server (`docsStub.ts`, synthetic pages): the tree, a page, the cache (a second open sends no request, also from a new service), the age limit, offline with and without a cached page, a page the version lacks, the request headers, no request from the cache readers (also for the hover description, with the cache filled by the stub and a count of requests), the cache size limit, a damaged answer, a damaged cached table, a cache that cannot be written, a long page name, the choice of a version, the offers for a missing page, the search (typos, prefixes, numbers, the bound on the work of a query), and the sanitizer with a hostile page and a random-text sweep.
- `clients/vscode/src/docsImages.test.ts` runs the images against the stub with synthetic images: the types and the request headers, one request for one image, the cache (age limit, offline, a damaged entry, the size limit), the setting off, each answer that is not an image to show, the addresses that are not asked, redirects, the limits of a page, a cancel, and the checks of a re-encoded image.
- `crates/oxabl/tests/lsp_tests/doc_entry_lsp.rs` asks `oxabl/docEntry` of a real `oxabl lsp` for each kind of name, and for names that must give no page (a member of the workspace's class, or of a class that is not found, with the name of a handle attribute).
- The scenario `docs-view` of `clients/vscode/test/e2e` runs the command in a real VS Code against a fake API: the right pages are asked for, a second open sends no request, and the page's script does not run. It also checks that an image of the page shows in the webview as a `data:` URL, that no request goes to another server, that the image is kept re-encoded, the large view with mouse and keyboard, a high contrast theme, and the setting off.

## Not in this change

- The count of uses of a built-in in the workspace, with a link to the list. The references machinery has no referent for a built-in keyword.
- The doc comments of a class of the workspace (#450).
