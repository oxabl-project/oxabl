# oxabl — ABL tooling

oxabl is **cutting-edge, fast ABL tooling.**

oxabl provides syntax highlighting, code and schema completion, inlay and hover hints, linting with built-in rules with quick fixes, formatting, source actions, go to definition/implementation, find all references, **AVM debugger support**, built-in documentation and schema views, **the oxabl build pipeline**, full agentic support with skills and MCP, and more.

**Available For**: Windows and Linux x86_64

## Getting Started

Using oxabl is easy, and just requires setting up one config file.

> Disable any other extensions that provide ABL language features so they don't conflict with oxabl.

1. **Install the extension.** The `oxabl` binary comes packaged with the extension, so there is nothing else to install.
2. **Generate `oxabl.toml`.** Open your project folder and run **oxabl: Initialize Project** from the Command Palette (or run `oxabl init` if you also use the standalone CLI). oxabl imports your existing `openedge-project.json` or `.propath` — or scans your project directory and local OpenEdge installation — and opens the new `oxabl.toml` for you to review.

You can also create or edit `oxabl.toml` by hand. [The complete `oxabl.toml` reference can be found here](https://docs.oxabl.org/toolchain/configure/oxabl-toml/). Here's a simple example:

> Every table is optional except [workspace], which requires a name.

```toml
[workspace]
name = "acme"

[workspace.sources]
include_paths = ["src"] # point this at the path on your host that holds your OpenEdge includes

[workspace.schema]
files = ["schema/sports.df"] # point this at your .df files, dumped from your OpenEdge database

[workspace.preprocessor]
proversion = "12.8" # The installed OpenEdge version
databases = ["sports"] # named list of databases

[workspace.lint]
enable = ["strict.locks"] # several additional lint groups are available besides the default
unused-variable = "info" # each rule's alert level can be configured

[[workspace.lint.overrides]]
files = ["src/legacy/**"] # disable diagnostics on a specific folder
disable = ["strict"]

[workspace.style] # The formatter can be configured to your liking or adjusted to adhere to your organisation's style guide
indent_size = 2
keyword_case = "Uppercase"

[build]
output = "build/r" # where the compiled r-code goes

[build.workers]
# The OpenEdge runtime that compiles your code, from a default installation.
# On Windows: "C:\\Progress\\OpenEdge\\bin\\_progres.exe" and DLC = "C:\\Progress\\OpenEdge"
command = ["/usr/dlc/bin/_progres", "-b", "-q", "-pf", "build.pf", "-p", "{program}"] # build.pf connects your databases
env = { DLC = "/usr/dlc" }
```

Once `[build]` is configured, opening your project in VS Code builds it automatically with the OpenEdge runtime on your host and caches the results for later builds.

That's it! Enjoy using oxabl and explore more features and setup below.

> **Good to know**: oxabl can target OpenEdge runtimes directly on the host, or ones that run in a container, such as dev containers.

## Features

See all of oxabl's major features with screenshots at [oxabl.org/vscode](https://oxabl.org/vscode/).

- Semantic Syntax Highlighting
- ABL Snippets for common behaviour
- Code completion for:
    - Statements valid at the cursor (aware of semantics)
    - tables, fields, buffers, and temp-tables
    - variables
    - built-in functions, methods, classes, procedures, and statements with parameter placeholders
    - user-defined functions, methods, classes, and procedures with parameter placeholders
    - Handle attributes and methods after SESSION: or a HANDLE
    - Class members, including inherited ones
    - Interfaces and enums
    - Automatically adds the USING statement for classes added via code completion
    - Preprocessor names
- ABL Schema viewer for detailed in-editor review
- `.df` schema files as a language: highlighting, diagnostics, outline, folding, hover and completion
- Agents
    - Built-in Copilot tools for VS Code
    - Built-in MCP server for any other agent
- Database hints
    - The index each search uses
    - WHOLE-INDEX searches
    - The lock a read takes by default
    - Transaction and buffer scope
    - Tables each routine reads and writes
- Transaction view that moves no code: bars in the gutter over each transaction block and buffer scope, the reason on hover, the transaction at the cursor in the status bar and an **ABL Transactions** view (the bars and the hover are off until you set `oxabl.transactionView.marks`)
- Hover hints
    - Signatures of procedures, functions, and methods
    - Tables read, written and locked
    - Field type, format, label, and indexes
    - Signature help
    - Parameter-name hints
- In-editor diagnostics at the line and column level
    - oxabl lint findings
    - Semantic errors
    - Errors and warnings of the OpenEdge compiler
    - Check syntax on unsaved text
    - Quick fixes
- Source actions
    - Fix keyword case (based on formatter preference)
    - Organise USINGs (removes unused ones)
    - Expand abbreviations (def -> define)
    - Strip AppBuilder markup
- Refactorings
    - Extract to variable
    - Inline variable
- Format
    - Format document
    - Format selection
    - Format on save
    - Format on paste
- Navigation
    - Go to definition
    - Go to implementation
    - Find all references
    - Rename symbol, also classes, class members and programs. A rename of a class or a program renames its file (press Ctrl+Enter in the rename box to see the changes first)
    - Call hierarchy
    - Go to symbol in workspace
    - Outline
    - Type hierarchy
    - Go to super method
    - Clickable links to include files and program names
    - Highlight uses of the symbol the cursor is on
    - Check an include file inside the program you pick
    - Inactive &IF branches are dimmed
    - Expanded compile unit, the source as the compiler reads it
- Debugger
    - F5 to debug a file
    - `launch.json` is supported for custom setups
    - Run a class method with no parameters (`program` is the `.cls` file, `method` its name)
    - Requires debugging to be enabled for the OpenEdge installation (`proDebugEnable -enable-all`)
    - Breakpoints in programs, include files, and classes
    - Locals, parameters, buffers, temp-tables and objects
    - Debug console
    - Attach to a running AVM
    - Conditions, hit counts, and logpoints
    - Set the value of variables or fields while paused in the debugger
    - Target AVMs in containers as well
- OpenEdge Tools
    - Assuming these are installed on the host, oxabl can open these through the command palette
    - Run program (can target the host or a container)
    - Procedure editor
    - AppBuilder (Windows)
    - Data Dictionary
    - ProEnv
- Progress documentation
    - Shift+F1 on keywords, functions, system handles, and built-in classes
    - Select your project's OpenEdge version
    - Fast search
    - Offline once opened (documentation is fetched then cached on your host)
- Build
    - Builds on open of projects, and on save of files
    - Compiles only what a change reaches
    - Local and shared compile cache support
    - Compiler listings and debug listings
    - Preprocessed source
    - Build progress in status bar
    - XREF, as text, or XML
    - One language server is started per project in the workspace, each project should receive its own `oxabl.toml`.
    - Nothing builds or runs in an untrusted folder.

## Requirements

VS Code 1.95 or newer, OpenEdge is required for building, running, and debugging ABL.

Officially, oxabl supports OpenEdge 12.8. Most features should work with other versions.

## Installing and updates

Install oxabl from the Visual Studio Marketplace or Open VSX (VSCodium, Cursor and other editors use Open VSX). The store updates it. Each release also has VSIX files on [GitHub Releases](https://github.com/oxabl-project/oxabl/releases) for a machine with no store access; an extension installed from a VSIX does not update itself.

## Configuration

[The complete `oxabl.toml` reference can be found here.](https://docs.oxabl.org/toolchain/configure/oxabl-toml/)

With the Even Better TOML extension installed, `oxabl.toml` has completion, hover and validation while you type.

## Known Issues

Other ABL extensions also provide a grammar and language features for ABL files. When two grammars claim the same files, VS Code picks only one, so the colours can be wrong. Two language features at once also give duplicate completions, hovers and diagnostics. Disable the other ABL extensions in a workspace where you use oxabl.

## Something missing?

[Please submit an issue on GitHub if you have a feature request.](https://github.com/oxabl-project/oxabl/issues)

## Links

- [Homepage](https://oxabl.org/)
- [Docs](https://docs.oxabl.org/)
- [Issues](https://github.com/oxabl-project/oxabl/issues)
- [License (MIT)](https://github.com/oxabl-project/oxabl?tab=MIT-1-ov-file)
