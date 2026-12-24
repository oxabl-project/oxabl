use std::borrow::Cow;
use std::cell::OnceCell;
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::rc::Rc;
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Instant;

#[cfg(not(any(windows, target_arch = "wasm32", oxabl_system_allocator)))]
#[global_allocator]
static GLOBAL: tikv_jemallocator::Jemalloc = tikv_jemallocator::Jemalloc;

mod baseline;
mod build_cmd;
mod build_probe;
mod build_run;
mod build_view;
mod cache_dir;
mod check_delta;
mod check_fix;
mod check_hygiene;
mod ci_output;
mod clean_cmd;
mod display_path;
mod doc_cmd;
mod dotnet_cmd;
mod effects_cmd;
mod explain;
mod fix_cmd;
mod index_store;
mod init_cmd;
mod mcp;
mod paths;
mod project;
mod rename_cmd;
mod run_cmd;
mod schema_cache;
mod schema_cmd;
mod schema_drift;
mod schema_inline;
mod self_update;
mod skill;
mod source_note;
mod unused_cmd;
mod usage_walk;
mod watch;

use clap::Parser as ClapParser;
use indicatif::{ProgressBar, ProgressStyle};
use oxabl_analyze::{CollectedDiagnostics, dump_json_with_diagnostics, dump_text_with_diagnostics};
use oxabl_common::{Diagnostic, FileId, SourceMap, SourceResolver, render_diagnostics};
use oxabl_pipeline::{
    ConfigOverrides, ConfigWarning, FormatPipeline, LintPipeline, PipelineConfig, ROOT_FILE_ID,
    position,
};
use oxabl_preprocessor::Preprocessor;
use oxabl_style::StyleGuide;
use oxabl_workspace::{
    CachedFileSystem, EncodedFileSystem, FeaturesConfig, FileSystem, SourceDecoding, discover_path,
    discover_path_in_excluding, walk_include_fragments_excluding,
};
use serde::Serialize;

#[derive(ClapParser)]
#[command(
    name = "oxabl",
    version,
    about = "High-performance tooling for Progress ABL"
)]
enum Cli {
    /// Lint ABL source and report formatting drift — the one pre-commit gate.
    ///
    /// Two channels, deliberately not merged: lint diagnostics are
    /// span-anchored findings, while format drift is a per-file boolean. Folding
    /// the second into the first would mean inventing spans that do not exist,
    /// so `--json` carries two findings keys instead of one array.
    ///
    /// Exit codes: `0` with neither a lint finding nor drift, `1` when
    /// either is present (or a file could not be read or analyzed), `2` on a
    /// usage or config error. `--json` adds `6` for a serialization failure,
    /// matching `analyze`.
    ///
    /// A config error means an `oxabl.toml` this run could not **use** — which is
    /// broader than malformed TOML. Parsing is strict (unknown fields are
    /// rejected), so a syntactically valid file naming a key oxabl does not know —
    /// a misspelled `[workspace.style]` key, say — is a config error too. An
    /// unknown `[workspace.lint]` rule or group name is only a warning: that one
    /// entry is ignored and the rest of the table still applies. Alone among the subcommands, `check` refuses to run on one rather
    /// than degrading to defaults: those defaults would drop the project's
    /// `[workspace.lint]` severities, `off` included, so the gate would report
    /// findings for switched-off rules and could still exit 0 — a wrong answer
    /// under a green light.
    /// Non-fatal problems (a schema file that would not load, a `--schema`
    /// directory that matched nothing) stay `warning:` lines and do not move the
    /// exit code.
    ///
    /// `[workspace.features]` in `oxabl.toml` turns a channel off: `diagnostics =
    /// false` skips the parse, semantic and lint findings, `format = false` skips
    /// the drift channel, each with a note on stderr. With both off there is
    /// nothing to check (exit 2).
    ///
    /// `oxabl format --check` remains the format pipeline's granular dry-run —
    /// the *same* pipeline this command calls, so the two cannot diverge.
    Check {
        /// Path to a directory or single file to check. With none, the whole
        /// project of the current directory: the nearest `oxabl.toml` at or
        /// above it. `--fix` writes files, so it needs a path.
        path: Option<PathBuf>,

        /// Output results as JSON
        #[arg(long)]
        json: bool,

        /// What to print on stdout. `--json` is `--format json`.
        ///
        /// `sarif` and `github` hold the findings of the `--json` report, with
        /// lines and columns. With `--baseline` they hold new findings only.
        #[arg(long, value_enum, value_name = "FORMAT", conflicts_with = "json")]
        format: Option<CheckFormat>,

        /// Skip preprocessing: do not expand includes or evaluate `&IF`.
        ///
        /// Preprocessing is **on by default** here, unlike `conformance` and
        /// `analyze`. A lint gate that does not expand includes cannot see
        /// the symbols an include declares, so it reports every one of them as
        /// `undefined-symbol` — a flood of findings about the caller's own
        /// correct code. The language server always preprocesses, so leaving it
        /// off by default would make the gate and the editor disagree on any
        /// project that uses an include, which is exactly what the shared
        /// pipeline exists to prevent.
        ///
        /// Skipping it is still useful for a fast structural pass over a tree
        /// whose include paths are not configured; expect undefined-symbol noise
        /// if the source relies on includes.
        #[arg(long = "no-preprocess")]
        no_preprocess: bool,

        /// Accepted and ignored: preprocessing is the default for `check`.
        ///
        /// Kept so an invocation written against the flag's earlier opt-in form
        /// keeps working and keeps meaning the same thing. Hidden because it is
        /// now a no-op.
        #[arg(long, hide = true)]
        preprocess: bool,

        /// Include search paths (can be specified multiple times)
        #[arg(long = "include-path", short = 'I')]
        include_paths: Vec<PathBuf>,

        /// Path to a `.df` schema file (or a directory of them) driving
        /// schema-backed resolution — field validation, field types, and the
        /// unknown-table/field rule.
        #[arg(long = "schema")]
        schema: Option<PathBuf>,

        /// Suppress lint findings; parse/semantic errors still gate.
        ///
        /// A **filter on the reported set**, not a skipped run — the same meaning
        /// `analyze --no-lint` has always had. The pipeline that produces lint
        /// findings is also the only source of `PARSE001` and the semantic
        /// diagnostics, so skipping it would let a file oxabl cannot even parse
        /// pass the gate with a green exit code.
        #[arg(long)]
        no_lint: bool,

        /// Suppress the format-drift channel: report lint findings only.
        #[arg(long)]
        no_format: bool,

        /// Do not report findings recorded in this baseline file, so the gate
        /// fails only on new ones.
        ///
        /// A finding matches by rule code, workspace-relative path and a hash
        /// of the flagged source line, so edits elsewhere in the file do not
        /// unmatch it. Counts of new, baselined and stale (fixed) entries go to
        /// stderr. A missing or unreadable file is a usage error (exit 2).
        #[arg(long, value_name = "FILE")]
        baseline: Option<PathBuf>,

        /// Write every current finding to the `--baseline` file, then report
        /// none of them.
        ///
        /// Entries for files outside this run are kept, and entries for fixed
        /// findings are removed. Format drift and per-file failures still set
        /// the exit code.
        #[arg(long, requires = "baseline", conflicts_with = "no_lint")]
        update_baseline: bool,

        /// Fail (exit 1) when the `--baseline` file holds an entry for a finding
        /// that is fixed, and name each such entry.
        ///
        /// The file then only gets smaller: `--update-baseline` removes the
        /// entries. `ratchet = true` in `[workspace.baseline]` of `oxabl.toml`
        /// does the same for every run with `--baseline`.
        #[arg(long, requires = "baseline", conflicts_with = "no_lint")]
        ratchet: bool,

        /// Also report the semantic and lint findings that sit in an include.
        ///
        /// Each one is a finding about **one root after expansion**, never about
        /// the workspace: "unused" means unused in that root's compilation unit,
        /// and another root may read the variable. It is reported at the include
        /// file's own path and line, with the root and the include chain that
        /// produced it. An include that several roots include is reported once
        /// per root; an include that one root expands several times is reported
        /// once per distinct finding, listing every expansion.
        ///
        /// Off by default, so a plain run keeps its findings, ordering and exit
        /// code. The findings count toward the exit code when it is on. Not
        /// combinable with `--baseline`. `--json` adds an `include_diagnostics`
        /// array.
        #[arg(long, conflicts_with = "baseline")]
        include_findings: bool,

        /// Fail (exit 1) when a root is encrypted (XCODE), or reaches an
        /// encrypted include, and so is not checked. An encrypted include file
        /// of a walked directory is only warned about.
        ///
        /// Off by default: such a root is reported with the warning `SOURCE001`
        /// and the run passes. With the flag, a run that skipped a file cannot
        /// look like a run that checked it.
        #[arg(long)]
        fail_on_encrypted: bool,
        /// Print counts per rule and per file, and not each finding.
        ///
        /// The text output lists the rules by count, then the files with the most
        /// findings (`--summary-top` of them). It counts the findings that the
        /// run reports: with `--baseline`, the new ones; with
        /// `--include-findings`, those too, by the include file. The exit code
        /// does not change. With `--baseline` it also counts the baselined
        /// findings per rule and per directory. `--json` keeps `diagnostics` and
        /// adds a `summary` object. Not combinable with `--watch`.
        #[arg(long, conflicts_with = "watch")]
        summary: bool,

        /// How many files, and with `--baseline` directories, `--summary` lists.
        #[arg(
            long,
            requires = "summary",
            value_name = "N",
            default_value_t = 10,
            value_parser = clap::value_parser!(u32).range(1..)
        )]
        summary_top: u32,

        /// Number of files analysed at once. Defaults to the available cores;
        /// `1` analyses one file at a time.
        ///
        /// Output, exit code and baseline file are the same at every value:
        /// results are reported in file order.
        #[arg(long, short = 'j', value_name = "N", value_parser = clap::value_parser!(u32).range(1..))]
        jobs: Option<u32>,

        /// Check once, then watch the tree and the include paths, and re-check
        /// the files that changed and the files that depend on them.
        ///
        /// Only files whose findings changed are printed. A change to
        /// `oxabl.toml` or a `.df` file re-checks everything. Stop with Ctrl-C
        /// (exit 0). Not combinable with `--json` or `--baseline`.
        #[arg(long, conflicts_with_all = ["json", "baseline"])]
        watch: bool,

        /// Apply the preferred fix of each reported finding, and write the files.
        ///
        /// A fix is a text edit that removes its finding: `NO-UNDO` added to a
        /// definition, an unused variable removed, a lock added to a read, a
        /// `USING` added. Only findings that the run reports are fixed, so a
        /// baselined finding is not. A file is written only when all its fixes
        /// apply, the token guard of the formatter holds for the whole file, and
        /// the fixed text parses; otherwise it stays as it is and a `not fixed`
        /// line on stderr says why. The write goes through a temporary file and
        /// a rename.
        ///
        /// One pass: the findings, the format channel and the exit code are those
        /// of the files as they are on disk after the fixes. `--json` adds a `fix`
        /// object. Not combinable with `--no-lint`, `--update-baseline` or
        /// `--watch`.
        #[arg(long, conflicts_with_all = ["no_lint", "update_baseline", "watch"])]
        fix: bool,

        /// Fix only these rules, by code or by name (`TX006`, `missing-no-undo`).
        /// Repeat the option or separate the rules with commas.
        #[arg(long, requires = "fix", value_name = "RULE", value_delimiter = ',')]
        fix_only: Vec<String>,
    },
    /// Walk a tree and report the parser's conformance: how many files parse,
    /// which ones fail and where, and the ranked error patterns behind the
    /// failures.
    ///
    /// This is the parser-refinement instrument, not a user-facing check — it
    /// answers "how much ABL can oxabl parse today?", which is a question about
    /// oxabl rather than about the caller's source. It is deliberately
    /// **hidden** from `--help`: it stays reachable and documented for
    /// the corpus loop and the A/B gate without growing the advertised CLI
    /// surface.
    #[command(hide = true)]
    Conformance {
        /// Path to a directory or single file to walk
        path: PathBuf,

        /// Output results as JSON
        #[arg(long)]
        json: bool,

        /// Enable preprocessing (include expansion, &IF evaluation)
        #[arg(long)]
        preprocess: bool,

        /// Include search paths (can be specified multiple times)
        #[arg(long = "include-path", short = 'I')]
        include_paths: Vec<PathBuf>,

        /// Show AST context on parse failure (single-file mode only)
        #[arg(long)]
        debug: bool,

        /// Number of files parsed at once. Defaults to the available cores;
        /// `1` parses one file at a time.
        ///
        /// Output and exit code are the same at every value: results are
        /// reported in file order. `--debug` always runs on one thread.
        #[arg(long, short = 'j', value_name = "N", value_parser = clap::value_parser!(u32).range(1..))]
        jobs: Option<u32>,
    },
    /// Parse + semantic-analyze a single ABL file and dump the resolved model.
    ///
    /// This is the semantic layer's introspection tool, not a gate: it answers
    /// "what did oxabl understand about this file?", so it **exits 0 whatever it
    /// finds**. A file full of lint findings and a clean one are the same
    /// success here; `oxabl check` is the command whose exit code means something.
    ///
    /// Deliberately **hidden** from `--help`, alongside `conformance`: it is
    /// a debugging instrument for oxabl's own model, so it earns its own command
    /// but not a place in the advertised surface. It stays fully reachable and
    /// `oxabl analyze --help` works as normal.
    ///
    /// Exit codes: `0` on a successful dump regardless of diagnostics, `2` when
    /// the file cannot be read, `3` on a fatal preprocessing failure (no model to
    /// dump), `4` on a contained internal panic, `6` on a serialization failure,
    /// `7` on an unrecognized `--format`. Single-file by design, which is why a
    /// panic aborts here rather than being reported-and-skipped as `check` does:
    /// there is no "rest of the walk" to protect.
    #[command(hide = true)]
    Analyze {
        /// Path to the ABL source file to analyze.
        path: PathBuf,

        /// Output format: `json` (stable, versioned) or `text` (human-oriented).
        #[arg(long, default_value = "json")]
        format: String,

        /// Drop lint findings from the dump (semantic-layer diagnostics only).
        ///
        /// A **filter on the result**, not a skipped pass: the envelope still
        /// wants the semantic model, so the pipeline runs either way and the
        /// lint-sourced diagnostics are removed from the reported set. `check
        /// --no-lint` means the same thing, for the same reason.
        #[arg(long)]
        no_lint: bool,

        /// Enable preprocessing (include expansion, &IF evaluation).
        #[arg(long)]
        preprocess: bool,

        /// Include search paths (can be specified multiple times).
        #[arg(long = "include-path", short = 'I')]
        include_paths: Vec<PathBuf>,

        /// Path to a `.df` schema file driving schema-backed resolution
        /// (field validation, field types, unknown-table/field lint).
        #[arg(long = "schema")]
        schema: Option<PathBuf>,
    },
    /// Show direct database effects and transitive summaries of each unit.
    ///
    /// `--calls` shows the call map of the file instead: for each routine, the
    /// routines of the file that it calls and that call it, the programs it
    /// runs and the classes it creates, and the buffers and temp-tables of the
    /// file level that it reads, positions or writes.
    Explain {
        /// ABL file, optionally followed by a one-based root line number.
        file: String,
        /// Output a versioned JSON document.
        #[arg(long)]
        json: bool,
        /// Show the call map of the file, not the effects.
        #[arg(long)]
        calls: bool,
        /// Include search path (repeatable).
        #[arg(long = "include-path", short = 'I')]
        include_paths: Vec<PathBuf>,
        /// Schema file or directory.
        #[arg(long = "schema")]
        schema: Option<PathBuf>,
    },
    /// Reports from the database effects of every file of a workspace.
    ///
    /// `--index-report` lists, for each table a statement touches, the indexes
    /// that no known search chose, the indexes that DF008 calls redundant, and
    /// the searches that read a whole index. A search that oxabl cannot place
    /// (a dynamic query, a statement it skips) is listed apart and never counts
    /// as a use. A PATH that is a folder or a file inside the workspace makes a
    /// partial report: an index is unused only in the files read. `--relations` lists the relations between tables that the joins
    /// of the workspace and the schema show (an OF join, an equality of a WHERE,
    /// field names that match a unique key), each with its evidence and a
    /// confidence; `oxabl-relations.toml` beside `oxabl.toml` confirms or rejects
    /// one. Exit 0 with a report, 2 for a configuration error, no schema, or a
    /// table the schema does not have.
    Effects(effects_cmd::EffectsArgs),
    /// A model of the API of the workspace, as JSON.
    ///
    /// The model holds each file read (a unit), each include file with the
    /// arguments it reads and the names it defines, and each class, interface
    /// and enum with its members, annotations and places. It has its own
    /// version (`format_version`) and a JSON Schema. An item that oxabl cannot
    /// read whole has `"complete": false` and the reasons.
    ///
    /// The model lists the HTTP routes too: from `*.handlers` files, and from
    /// the `openedge.properties` files and conventions that `[routes]` of
    /// oxabl.toml names.
    ///
    /// Exit 0 with the model, 1 when a file of it or a route file could not be
    /// read, 2 for a usage, configuration or output error.
    Doc(doc_cmd::DocArgs),
    /// The routines and members that nothing in the workspace calls.
    ///
    /// Reports the internal procedures and functions, and the public and
    /// protected methods, properties and variables of classes, that find
    /// references gives no use of. Each row has one of two answers: nothing
    /// calls it, or nothing calls it but the answer is incomplete, with the
    /// reasons (a `RUN VALUE`, a `DYNAMIC-INVOKE`, an override, a
    /// `SUBSCRIBE`, and so on). Callers outside the workspace are not known.
    /// `[workspace.unused]` of `oxabl.toml` names the entry points to leave
    /// out. Exit 0 with a report, 2 for a usage or configuration error.
    Unused(unused_cmd::UnusedArgs),
    /// Format ABL source: fix layout (indentation, blank-line runs, comment
    /// placement) in place, or check/print without writing.
    ///
    /// v1 is layout-only and no-movement. It never renames identifiers, reorders
    /// statements, or rewrites comment bodies. Notably, long lines are left
    /// exactly as written: the resolved style's `wrap_long_lines` /
    /// `max_line_length` fields are read but deliberately NOT enforced in v1 — a
    /// 200-column line stays 200 columns. Reflow is deferred to a future version.
    ///
    /// Style resolution precedence: --style <preset|path> > oxabl.toml
    /// [workspace.style] > the safe non-mangling default. Any file that cannot be
    /// formatted faithfully (parse errors, or output that would alter the token
    /// stream) is left byte-for-byte unchanged and the reason is reported.
    ///
    /// An `oxabl.toml` this run cannot use is a config error (exit 2), as for
    /// `check`; `--style` skips the file instead. `format = false` in
    /// `[workspace.features]` also exits 2 and writes nothing; `--style` skips
    /// that switch too.
    Format {
        /// Path to a single ABL file or a directory to format
        /// (`.p`/`.w`/`.cls`/`.v` under a directory). Only `--check` takes
        /// none: it then checks the whole project of the current directory,
        /// which is the nearest `oxabl.toml` at or above it.
        path: Option<PathBuf>,

        /// CI mode: exit non-zero if any file would change; write nothing.
        #[arg(long, conflicts_with = "stdout")]
        check: bool,

        /// Print the formatted result to stdout; leave the file on disk
        /// unchanged. Single file only.
        #[arg(long, requires = "path")]
        stdout: bool,

        /// Style to format with: a named preset (`oestandards`,
        /// `consultingwerk`) or a path to a `.toml` style file. Overrides any
        /// discovered `oxabl.toml [workspace.style]` wholesale.
        #[arg(long)]
        style: Option<String>,

        /// Number of files formatted at once. Defaults to the available cores;
        /// `1` formats one file at a time.
        ///
        /// Output and exit code are the same at every value: results are
        /// reported in file order.
        #[arg(long, short = 'j', value_name = "N", value_parser = clap::value_parser!(u32).range(1..))]
        jobs: Option<u32>,
    },
    /// Apply the source actions in place: write keywords in the style's letter
    /// case, expand abbreviations such as `DEF VAR` to `DEFINE VARIABLE`,
    /// organize the `USING` statements, or strip the AppBuilder markup.
    ///
    /// The same edits as the `source.fixKeywordCase.oxabl`,
    /// `source.expandAbbreviations.oxabl`, `source.organizeImports.oxabl` and
    /// `source.stripAppBuilder.oxabl` code actions of the language server, for a
    /// CI job or a bulk change. The keyword fixes move nothing else: no layout, no
    /// identifier, no string, no comment, and no text that an include or a macro
    /// makes.
    ///
    /// `--organize-usings` sorts the `USING` statements by name in lower case, in
    /// each group of adjacent lines (a blank line starts a group), keeps a `FROM
    /// PROPATH` or `FROM ASSEMBLY` clause and the comments of each statement,
    /// removes a `USING` that nothing uses and adds the `USING` of a class that a
    /// `NEW` writes by its simple name when exactly one class of the include paths
    /// has it. The compiler takes the first import that gives a name, so a
    /// wildcard never moves, no `USING` crosses one, and imports of one simple name
    /// keep their order. It keeps a `USING`, and says why on stderr, when a name in
    /// a string, DYNAMIC-NEW, DYNAMIC-CAST, `Class:GetClass`, a CAST with a
    /// computed type, an include that did not resolve or a preprocessor reference
    /// may need it. It keeps a wildcard while the file writes a type name that no
    /// listed class, import or `Progress.Lang` gives, because the listing cannot
    /// show r-code. The classes come from the include paths of `oxabl.toml`, which
    /// `--style` skips.
    ///
    /// `--strip-appbuilder` removes the `&ANALYZE-SUSPEND` and `&ANALYZE-RESUME`
    /// lines and the one-line `_UIB-CODE-BLOCK`, `_UIB-PREPROCESSOR-BLOCK` and
    /// `_XFTR` marker comments, and keeps every line of code. A file with no
    /// markers no longer opens in the AppBuilder. The steps run in this order:
    /// markup, keywords, `USING`s.
    ///
    /// The letter case of the keyword fixes is the `keyword_case` of the resolved
    /// style; with `Preserve`, `--keyword-case` has nothing to apply and exits 2.
    /// An abbreviation that the file also uses as a name (a variable `term`, a
    /// call `LOG(x)`) is left as written, and so is a word that names something
    /// in the file (a variable `procedure`), a member after `:`, a file name and
    /// a class name. A file that does not parse is left unchanged, and the reason
    /// is reported. A file is replaced through a temporary file and a rename: the
    /// new file belongs to the user who runs the command (owner, group and ACLs
    /// are not copied), a hard link keeps the old text, and a file that is not
    /// writable is refused.
    ///
    /// Style resolution and the `[workspace.features]` switch are those of
    /// `oxabl format`. The exit codes are 0, 1 (`--check` and a file would
    /// change, or an I/O error), 2 (usage) and 3 (`--check` and a file could not
    /// be checked).
    #[command(group(
        clap::ArgGroup::new("fixes")
            .required(true)
            .multiple(true)
            .args([
                "keyword_case",
                "expand_abbreviations",
                "organize_usings",
                "strip_appbuilder"
            ])
    ))]
    Fix {
        /// Path to a single ABL file or a directory to fix
        /// (`.p`/`.w`/`.cls`/`.v` under a directory).
        path: PathBuf,

        /// Write keywords in the letter case of `keyword_case`.
        #[arg(long)]
        keyword_case: bool,

        /// Write abbreviated keywords in full.
        #[arg(long)]
        expand_abbreviations: bool,

        /// Sort the `USING` statements, remove those that nothing uses and add
        /// those that a `NEW` needs and one class resolves.
        #[arg(long)]
        organize_usings: bool,

        /// Remove the AppBuilder markers (`&ANALYZE-SUSPEND`, `&ANALYZE-RESUME`
        /// and the `_UIB-CODE-BLOCK`, `_UIB-PREPROCESSOR-BLOCK` and `_XFTR`
        /// comments), and keep all code.
        #[arg(long)]
        strip_appbuilder: bool,

        /// CI mode: write nothing. Exit 1 if any file would change, and exit 3
        /// if a file could not be checked: a file that does not parse (unless
        /// `--allow-unparsed`), a tripped guard or an internal panic.
        #[arg(long, conflicts_with = "stdout")]
        check: bool,

        /// With `--check`, do not fail the run for a file that does not parse.
        /// A tripped guard or an internal panic still fails it.
        #[arg(long, requires = "check")]
        allow_unparsed: bool,

        /// Print the fixed result to stdout; leave the file on disk unchanged.
        /// Single file only.
        #[arg(long)]
        stdout: bool,

        /// Style to take `keyword_case` from: a named preset (`oestandards`,
        /// `consultingwerk`) or a path to a `.toml` style file. Overrides any
        /// discovered `oxabl.toml [workspace.style]` wholesale.
        #[arg(long)]
        style: Option<String>,

        /// Number of files fixed at once. Defaults to the available cores.
        #[arg(long, short = 'j', value_name = "N", value_parser = clap::value_parser!(u32).range(1..))]
        jobs: Option<u32>,
    },
    /// Rename the name at a place of a file in every file of the workspace.
    // Hidden: the advertised surface stays settled; the language server's
    // rename is the product, this is the same edit for scripts and checks.
    ///
    /// The place is `FILE:LINE:COLUMN`, counted from 1. The edits are those of
    /// the language server's rename: they cover a variable, a parameter, a
    /// buffer, a temp-table and its fields, a procedure, a function, a method,
    /// property or event with its overrides, and a name declared in an include.
    /// A class, an interface or a program is renamed with its file. A file that oxabl cannot read in full (encrypted source, or an include that
    /// is encrypted or that no include path holds) is skipped and named on
    /// stderr. When a use may hide in a file that oxabl reads, the new name is
    /// not a name or is a keyword, or it clashes with a declared name, nothing is
    /// written and each reason is printed. A call with a computed name (`RUN
    /// VALUE`, `DYNAMIC-INVOKE`, `DYNAMIC-NEW` and the like) and a string that
    /// can name the renamed thing do not stop the rename: the command prints
    /// one warning on stderr, with how many there are and the first of their
    /// places. The command writes every
    /// new file next to its old one first and then renames them one after
    /// another. A write that fails puts the files already renamed back. A crash
    /// during the renames can leave some files renamed, and a crash before them
    /// can leave `.NAME.oxabl-PID.tmp` files, with every real file whole. Exit
    /// codes: 0 renamed, 1 refused, 2 usage or failure.
    #[command(hide = true)]
    Rename {
        /// `FILE:LINE:COLUMN` of the name to rename.
        place: String,

        /// The new name, written as given.
        new_name: String,

        /// Workspace root. Defaults to the directory of the nearest `oxabl.toml`
        /// above the file.
        #[arg(long, value_name = "DIR")]
        root: Option<PathBuf>,

        /// Write nothing: list the files that would change.
        #[arg(long)]
        check: bool,
    },
    /// Run the language server over stdio (LSP), publishing live diagnostics.
    Lsp,
    /// Run a Model Context Protocol server over stdio, so a coding agent can ask
    /// about ABL code: diagnostics, definitions, references, hover, outlines,
    /// workspace symbols and database effects.
    ///
    /// It connects to the workspace daemon as `oxabl lsp` does, and shares its
    /// analysis with an editor that has the workspace open.
    Mcp {
        /// Workspace root. Defaults to the current directory.
        #[arg(long, value_name = "DIR")]
        root: Option<PathBuf>,

        /// Also serve the tools that start the worker command of `oxabl.toml`:
        /// `build`, `xref`, `listing` and `debug_listing`. The worker command is
        /// code from the workspace folder and MCP has no prompt to ask the
        /// person, so this option is the person's decision: use it only for a
        /// workspace you trust.
        #[arg(long)]
        allow_build: bool,
    },

    /// Run a Debug Adapter Protocol server over stdio, to debug a classic AVM
    /// session from any editor that speaks DAP.
    ///
    /// `launch` starts an AVM from a command list and stops it when the editor
    /// ends the session. `attach` connects to an AVM that runs with
    /// `-debugReady <port>`. The standard output carries only protocol messages.
    ///
    /// With `--read-pasoe`, it serves no editor: it reads the agent of a PASOE
    /// instance (the PROPATH, the startup parameters and the database
    /// connections that a `launch` with `pasoe` would take), prints what it
    /// read as JSON and exits. It reads files only.
    DebugAdapter {
        /// The directory of a PASOE instance: the file read is
        /// `<INSTANCE>/conf/openedge.properties`.
        #[arg(long, value_name = "INSTANCE", requires = "application")]
        read_pasoe: Option<PathBuf>,

        /// The ABL application of the instance (a name of `applications`).
        #[arg(long, value_name = "NAME", requires = "read_pasoe")]
        application: Option<String>,

        /// The instance directory as the AVM sees it, for `${CATALINA_BASE}`
        /// (default: the instance directory).
        #[arg(long, value_name = "PATH", requires = "read_pasoe")]
        avm_instance: Option<String>,

        /// A value for a `${NAME}` reference in the file, as `NAME=VALUE`. Repeat it.
        #[arg(long = "variable", value_name = "NAME=VALUE", requires = "read_pasoe")]
        variables: Vec<String>,

        /// Read the standard input to its end and drop it. The adapter starts
        /// this for the output of an AVM that it leaves running.
        #[arg(long, hide = true, conflicts_with = "read_pasoe")]
        discard_output: bool,
    },

    /// Check for a newer oxabl release and install it.
    // Hidden: the advertised surface stays at the commands every build has,
    // and a binary without the `self-update` feature only explains itself.
    #[command(hide = true)]
    ///
    /// Only a binary that the installer script or the VS Code extension put in
    /// place updates itself (exit 2 otherwise). Exit 3 when the check could not
    /// be established: network, API, an incomplete release or a failed
    /// verification. A binary built without the `self-update` feature exits 2.
    /// A managed binary also checks in the background, at most once a day;
    /// `CI` or `OXABL_NO_SELF_UPDATE` turn that off.
    SelfUpdate {
        /// Install nothing; print whether a newer release exists.
        #[arg(long)]
        check: bool,

        /// With `--check`, print the verdict as JSON.
        #[arg(long, requires = "check")]
        json: bool,

        /// The detached worker of the automatic check.
        #[arg(long, hide = true, conflicts_with_all = ["check", "json"])]
        background: bool,
    },
    /// Serve one workspace through the shared oxabl daemon.
    #[command(hide = true)]
    Daemon {
        /// Workspace root this daemon owns.
        workspace_root: PathBuf,

        /// Exit after this long with no client and no background work, and remove
        /// the registration: `never`, or a whole number with an optional unit `ms`,
        /// `s`, `m` or `h` (seconds without one). Default `10m`, or the value of
        /// `OXABL_DAEMON_IDLE_TIMEOUT`.
        #[arg(long, value_name = "DURATION")]
        idle_timeout: Option<String>,

        /// Exit with no message when another process holds the start lock: a client
        /// that starts the daemon again after such an exit has shown it once.
        #[arg(long, hide = true)]
        quiet_if_locked: bool,
    },
    /// Write the catalog of the .NET types of some assemblies, read from their
    /// metadata in pure Rust.
    ///
    /// ABL code for the .NET GUI uses classes that live in assemblies
    /// (`System.Windows.Forms.Form`, vendor controls). With a catalog, set as
    /// `[dotnet] catalog` in `oxabl.toml`, oxabl resolves those classes, completes
    /// their types and members, shows their signatures on hover, and reports a
    /// member that a class and its base types do not declare. With none, a .NET
    /// name is never reported. No .NET runtime and no OpenEdge are needed.
    ///
    /// The assemblies are the references of an OpenEdge `assemblies.xml`, found
    /// as `<name>.dll` in the directory of that file and in the `--assembly-dir`
    /// directories (on Windows also the framework directories); with no
    /// `assemblies.xml`, every `.dll` below the directories. `--root` reads
    /// `[dotnet]` of the `oxabl.toml` in that directory for what the flags leave
    /// out and, with no `--output`, writes the catalog to its `catalog` path.
    /// The JSON goes to standard output with no output path. A reference that no
    /// directory supplies and a file that is not a .NET assembly are warnings. The
    /// command writes nothing when no assembly could be read. Exit codes: 0
    /// written, 1 nothing readable, 2 usage or failure.
    DotnetCatalog {
        /// An OpenEdge `assemblies.xml` that names the assemblies to read.
        #[arg(long, value_name = "FILE")]
        assemblies: Option<PathBuf>,

        /// A directory of assembly files. Repeat for more than one.
        #[arg(long, value_name = "DIR")]
        assembly_dir: Vec<PathBuf>,

        /// The catalog file to write. `-` is standard output.
        #[arg(long, short = 'o', value_name = "FILE")]
        output: Option<PathBuf>,

        /// The directory of an `oxabl.toml` whose `[dotnet]` table supplies the
        /// inputs the flags leave out.
        #[arg(long, value_name = "DIR")]
        root: Option<PathBuf>,
    },
    /// Emit the JSON Schema for `oxabl.toml` to stdout.
    ///
    /// The schema is derived directly from the config structs
    /// (`WorkspaceConfig` and everything it embeds) via `schemars`, so it is
    /// the single source of truth and auto-covers every style + lint rule with
    /// no hand-maintained mirror. Editors (e.g. Even Better TOML) consume it for
    /// autocomplete/validation inside `oxabl.toml`.
    Schema,
    /// Commands about the database that the `.df` schema files describe.
    #[command(name = "db", visible_alias = "database")]
    Db {
        #[command(subcommand)]
        command: schema_cmd::Command,
    },
    /// Write a first `oxabl.toml` for a project.
    ///
    /// It imports the configuration that the project already has: an
    /// `openedge-project.json` (with its profiles and `.vscode/profile.json`),
    /// else a `.propath` of Progress Developer Studio, else it scans the
    /// directory for ABL sources and `.df` files. It reads those files once;
    /// no other oxabl command reads them. It also looks for a local OpenEdge
    /// installation (`DLC`, the `PATH`, the usual install directories) to read
    /// its `version` file. It starts no process and reads no Docker state.
    ///
    /// The file holds no path of this machine. What is specific to the
    /// machine (the installation directory, a worker command) is printed on
    /// stderr, and the file holds a commented template for it.
    ///
    /// The report goes to stderr. Stdout gets one line that names the file,
    /// or with `--stdout` the file itself.
    ///
    /// Exit codes: `0` when the file was written, printed, or would be
    /// written; `2` on a usage error, an `oxabl.toml` that exists (without
    /// `--force`), a project file that cannot be read, or an I/O error.
    Init {
        /// The project directory; `oxabl.toml` is written into it
        #[arg(value_name = "DIR", default_value = ".")]
        dir: PathBuf,

        /// Replace an `oxabl.toml` that exists
        #[arg(long, conflicts_with = "stdout")]
        force: bool,

        /// Write nothing; report what a run would import, skip and write
        #[arg(long, conflicts_with = "stdout")]
        dry_run: bool,

        /// Print the generated `oxabl.toml` to stdout and write no file
        #[arg(long)]
        stdout: bool,

        /// Import this `openedge-project.json` or `.propath` in place of the
        /// one in DIR
        #[arg(long, value_name = "FILE", conflicts_with = "no_import")]
        from: Option<PathBuf>,

        /// The profile of `openedge-project.json` to import. Default: the one
        /// that `.vscode/profile.json` names, else `default`
        #[arg(long, value_name = "NAME", conflicts_with = "no_import")]
        profile: Option<String>,

        /// Import no project file; scan the directory
        #[arg(long)]
        no_import: bool,

        /// Do not look for a local OpenEdge installation
        #[arg(long)]
        no_runtime_scan: bool,
    },
    /// Show or install the agent skill that teaches coding agents to use oxabl.
    ///
    /// The skill is a `SKILL.md` with reference files, in the Agent Skills
    /// format. It is built into the binary, so its text always matches the
    /// commands and flags of this version.
    Skill {
        #[command(subcommand)]
        command: skill::Command,
    },
    /// Start an OpenEdge session with the settings of the project.
    ///
    /// The session is built from `[build.workers]` (its command, with the
    /// databases that its `.pf` connects, and its `env`) and `[run]` (`mode`,
    /// `startup`, `parameters`, or a `command` of its own). The runtime PROPATH
    /// is the r-code directory, the root-relative paths, `include_paths` and
    /// the `PROPATH` of the environment, and is set in the `PROPATH` variable.
    /// A program is a file below the workspace, or a name on the PROPATH; the
    /// session finds it by its path below the first PROPATH directory that
    /// holds it. With no program, `[run].startup` starts. `--tool` opens an
    /// OpenEdge tool in place of a program. `--print-command` prints the
    /// command and its added environment and starts nothing; with `--json`, as
    /// one JSON document, for an editor that starts the command in its own
    /// terminal.
    /// On Windows the PROPATH is comma-separated, and a generated ini file
    /// below the state directory passes it to the client (`-basekey INI
    /// -ininame`), because the client ignores the `PROPATH` variable.
    /// Without `--print-command`, the session replaces this process on Unix,
    /// so its exit code is the command's own. On Windows this process waits
    /// for the session, which ends with it, and gives its exit code. Exit
    /// codes of this command: `2` on a
    /// usage or configuration error, `3` when OpenEdge is not installed or
    /// not found.
    Run {
        /// The workspace root. Defaults to the nearest ancestor of the current
        /// directory that holds an `oxabl.toml`.
        #[arg(long, value_name = "DIR")]
        root: Option<PathBuf>,

        /// A TOML file merged over `oxabl.toml`, as `oxabl build --config-overlay`.
        #[arg(long, value_name = "FILE")]
        config_overlay: Option<PathBuf>,

        /// The kind of session; overrides `[run].mode`.
        #[arg(long, value_name = "MODE", value_parser = ["batch", "character", "gui"], conflicts_with = "tool")]
        mode: Option<String>,

        /// Open an OpenEdge tool in place of a program: the Data Dictionary,
        /// the Procedure Editor, ProEnv or the AppBuilder. On Windows the
        /// Dictionary and the Editor are the graphical tools, and the
        /// AppBuilder runs only there.
        #[arg(long, value_name = "TOOL", value_parser = ["dictionary", "editor", "proenv", "appbuilder"], conflicts_with = "program")]
        tool: Option<String>,

        /// Print the command and the environment it adds, and start nothing.
        #[arg(long)]
        print_command: bool,

        /// With `--print-command`, print one JSON document.
        #[arg(long, requires = "print_command")]
        json: bool,

        /// The program to run: a file below the workspace or a name on the
        /// PROPATH. Default: `[run].startup`.
        #[arg(value_name = "PROGRAM")]
        program: Option<String>,
    },
    /// List the r-code that has no source, and remove the files of that list
    /// (docs/design/rcode-hygiene.md). It needs an oxabl.toml.
    ///
    /// Without `--remove` it lists and changes no file of the project. The list
    /// names each file to remove with its reason, and the r-code that cannot be
    /// judged, which is never removed. `--remove` judges the project again and
    /// removes a file of the last list only while its reason, size, time and
    /// bytes are the listed ones. It removes no directory. r-code that
    /// `oxabl build` owns, r-code below `$DLC` or a directory of
    /// `[workspace.sources].rcode_only`, and r-code outside the root are never
    /// removed. No build runs at the same time.
    ///
    /// Exit codes: `0` for a list or a removal, `2` on a usage or
    /// configuration error (`--remove` with no list included), `3` when a file
    /// cannot be removed or a build holds the workspace.
    Clean {
        /// Also list the r-code that is older than its source or an include.
        /// A checkout sets the times of its files, so they can be wrong.
        /// `--remove` takes this from the list.
        #[arg(long, conflicts_with = "remove")]
        stale: bool,

        /// Remove the files of the last list that are still what it showed.
        #[arg(long)]
        remove: bool,

        /// The workspace root; default: the nearest directory above the
        /// current one that holds an oxabl.toml.
        #[arg(long, value_name = "DIR")]
        root: Option<PathBuf>,

        /// A TOML file merged over `oxabl.toml`, as `oxabl build --config-overlay`.
        /// Give it to both runs when the build has one.
        #[arg(long, value_name = "FILE")]
        config_overlay: Option<PathBuf>,

        /// Print one JSON document.
        #[arg(long)]
        json: bool,
    },
    /// Build the ABL sources: plan, compile in dependency order, install.
    ///
    /// Refreshes the persisted dependency graph from the working tree (reading
    /// only the files that changed), then compiles the units that a change
    /// reaches on the workers that `[build.workers]` starts. `--plan` only
    /// lists those units, and why. `--probe` instead starts the worker pool,
    /// prints the environment identity and the schema identity of each
    /// database, and exits.
    /// `--view` and `--check-syntax` compile one file on a worker and show what
    /// the compiler made of it, with no r-code and no change to the store: the
    /// listing, the debug list, the XREF (text or XML), the preprocessed text,
    /// or only the messages of the compiler. The view goes to stdout and the
    /// messages to stderr; with `--json`, one document has both. Messages in
    /// an include file name the include file. `--stdin` compiles the text on
    /// standard input in place of the file, as an editor compiles an unsaved
    /// buffer.
    /// `--schema-drift` dumps each database that a worker connects, loads the
    /// dumps in connection order as one schema, and shows how that schema
    /// differs from the union of the `[workspace.schema]` files (as
    /// `oxabl db diff` shows it, with the database of each table). It compares
    /// the logical attributes; `--physical` adds areas, buffer pools and LOB
    /// storage. Exit `0` when they are the same and `1` when they differ.
    /// `--check-delta DELTA` loads the delta `.df` into a scratch database
    /// that this run makes (`[build.scratch]`, Unix only), after the
    /// `[workspace.schema]` files, and compiles against it the programs that
    /// depend on what the delta changes, and every program that oxabl could
    /// not read in full. It prints the compiler's messages. Exit `0` when the
    /// delta loads and everything compiles, `1` when OpenEdge refuses the load
    /// or a program has an error.
    /// Exit codes: `0` when everything compiled or a plan or a probe was
    /// printed, `1` when a unit failed to compile, `2` on a usage or
    /// configuration error (including workers that disagree), `3` when the
    /// store, the workspace or the workers could not be used, `130` when the
    /// command is cancelled.
    #[command(group = clap::ArgGroup::new("view_choice").args(["view", "check_syntax"]))]
    #[command(group = clap::ArgGroup::new("path_choice").args(["view", "check_syntax", "print_config"]))]
    Build {
        /// Print the plan and compile nothing.
        #[arg(long)]
        plan: bool,

        /// Start the worker pool and print what the workers report; with
        /// `--plan`, also key every unit.
        #[arg(long)]
        probe: bool,

        /// Also list the units that do not need to rebuild: with `--plan`,
        /// in the plan; in a build, as `up to date` lines, and each skipped
        /// unit. Not with `--json` in a build: its report has every unit the
        /// build touched.
        #[arg(long)]
        all: bool,

        /// In a build, list only the units that failed or did not run and the
        /// units with compiler messages, then the counts. The log file of
        /// the build still lists every unit the build touched.
        #[arg(long, conflicts_with_all = ["plan", "probe", "json", "all"])]
        quiet: bool,

        /// Treat these files as changed, as if each one had been edited: with
        /// `--plan`, list the units that reach them; in a build, compile
        /// them as well.
        #[arg(long, num_args = 1.., value_name = "PATH")]
        files: Vec<PathBuf>,

        /// Treat every file that differs from this git revision as changed:
        /// committed, staged and unstaged edits, deletions, renames and
        /// untracked files.
        #[arg(long, value_name = "REV", requires = "plan", conflicts_with = "files")]
        since: Option<String>,

        /// Print the plan, the probe or the schema drift as one JSON document.
        #[arg(long)]
        json: bool,

        /// The workspace root. Defaults to the directory of the nearest
        /// `oxabl.toml` at or above PATH, or above the current directory with
        /// no PATH.
        #[arg(long, value_name = "DIR")]
        root: Option<PathBuf>,

        /// A TOML file with the same schema as `oxabl.toml`, merged over it key
        /// by key (an array replaces). It may set `[workspace]` `name`,
        /// `sources`, `preprocessor` and `schema`, `[build]` and `[run]`. Without an
        /// `oxabl.toml` it is the whole configuration. `OXABL_BUILD_OVERLAY`
        /// names it too; the flag wins.
        #[arg(long, value_name = "FILE")]
        config_overlay: Option<PathBuf>,

        /// Print the effective configuration, each value with the flag,
        /// environment variable, overlay, `oxabl.toml` or default it came from,
        /// and stop. With `--json`, print it as a JSON document. With PATH,
        /// print the configuration that `check PATH` and `format PATH` use,
        /// which reads no overlay.
        #[arg(
            long,
            conflicts_with_all = ["plan", "probe", "all", "quiet", "files", "since", "events", "report", "fail_fast", "wait_lock", "yield_to_newer"]
        )]
        print_config: bool,

        /// Number of workers; overrides `[build.workers].count`.
        #[arg(long, value_name = "N", value_parser = clap::value_parser!(u32).range(1..))]
        workers: Option<u32>,

        /// Write one JSON object for each event to stdout while the build
        /// runs; the human output goes to stderr.
        #[arg(long, conflicts_with_all = ["plan", "probe", "json"])]
        events: bool,

        /// Write the per-unit results of the build to this file as JSON.
        #[arg(long, value_name = "FILE", conflicts_with_all = ["plan", "probe"])]
        report: Option<PathBuf>,

        /// Stop dispatching at the first failure.
        #[arg(long, conflicts_with_all = ["plan", "probe"])]
        fail_fast: bool,

        /// Neither read from nor write to any compile cache.
        #[arg(long, conflicts_with_all = ["plan", "probe"])]
        no_cache: bool,

        /// Do not use the remote cache; the local cache stays on.
        #[arg(long, conflicts_with_all = ["plan", "probe"])]
        no_remote_cache: bool,

        /// Wait up to this many seconds for the workspace lock instead of
        /// stopping when another build holds it.
        #[arg(long, value_name = "SECONDS", conflicts_with_all = ["plan", "probe"])]
        wait_lock: Option<u64>,

        /// Step aside for a newer build that does not yield: mark the workspace
        /// lock so another `oxabl build` without `--yield` stops this one
        /// (exit 130) instead of failing on the lock. A newer `--yield` build
        /// waits for the lock. For an editor or a wrapper; a terminal or
        /// agent build preempts it.
        #[arg(long = "yield", conflicts_with_all = ["plan", "probe"])]
        yield_to_newer: bool,

        /// Compile FILE and print one view of it instead of building.
        #[arg(
            long,
            value_name = "VIEW",
            value_parser = ["listing", "debug-list", "xref", "xref-xml", "preprocess"],
            requires = "file",
            conflicts_with_all = VIEW_CONFLICTS
        )]
        view: Option<String>,

        /// Compile FILE with no r-code and print the messages of the compiler.
        #[arg(long, requires = "file", conflicts_with_all = VIEW_CONFLICTS)]
        check_syntax: bool,

        /// With `--view` or `--check-syntax`, compile the text on standard
        /// input as the content of FILE.
        #[arg(long, requires = "file")]
        stdin: bool,

        /// Stop as `Ctrl-C` does when standard input ends. For a parent that
        /// holds a pipe on it, so the build ends with its parent.
        #[arg(long, hide = true, conflicts_with_all = ["stdin", "print_config"])]
        stop_on_stdin_eof: bool,

        /// Compare the databases that a worker connects with the configured
        /// `.df` files, and print the difference.
        #[arg(long, conflicts_with_all = SCHEMA_DRIFT_CONFLICTS)]
        schema_drift: bool,

        /// With `--schema-drift`, compare the physical attributes (areas,
        /// buffer pools, LOB storage) too.
        #[arg(long, requires = "schema_drift")]
        physical: bool,

        /// Load the delta `.df` FILE into a scratch database made for this
        /// run, after the `[workspace.schema]` files, and compile the programs
        /// it can affect against it. Needs `[build.scratch]`; Unix only.
        #[arg(long, value_name = "DELTA", conflicts_with_all = CHECK_DELTA_CONFLICTS)]
        check_delta: Option<PathBuf>,

        /// With `--check-delta`, the database that DELTA changes, when neither
        /// its name nor `[workspace.schema.database]` says.
        #[arg(long, value_name = "LDB", requires = "check_delta")]
        database: Option<String>,

        /// The file to compile for `--view` or `--check-syntax`, or the file or
        /// directory whose configuration `--print-config` prints.
        #[arg(value_name = "PATH", requires = "path_choice")]
        file: Option<PathBuf>,
    },
}

/// The options of a build that a view does not take.
const VIEW_CONFLICTS: [&str; 15] = [
    "plan",
    "probe",
    "all",
    "quiet",
    "files",
    "since",
    "print_config",
    "workers",
    "events",
    "report",
    "fail_fast",
    "no_cache",
    "no_remote_cache",
    "wait_lock",
    "yield_to_newer",
];

/// The options of a build that `--schema-drift` does not take.
const SCHEMA_DRIFT_CONFLICTS: [&str; 17] = [
    "plan",
    "probe",
    "all",
    "files",
    "since",
    "print_config",
    "workers",
    "events",
    "report",
    "fail_fast",
    "no_cache",
    "no_remote_cache",
    "wait_lock",
    "yield_to_newer",
    "view",
    "check_syntax",
    "stdin",
];

/// The options of a build that `--check-delta` does not take.
const CHECK_DELTA_CONFLICTS: [&str; 19] = [
    "plan",
    "probe",
    "all",
    "files",
    "since",
    "print_config",
    "workers",
    "events",
    "report",
    "fail_fast",
    "no_cache",
    "no_remote_cache",
    "wait_lock",
    "yield_to_newer",
    "view",
    "check_syntax",
    "stdin",
    "schema_drift",
    "physical",
];

enum FileResult {
    Success,
    ParseError {
        path: PathBuf,
        line: usize,
        col: usize,
        message: String,
    },
    IoError {
        path: PathBuf,
        error: String,
    },
    LexerPanic {
        path: PathBuf,
    },
}

#[derive(Serialize)]
struct JsonReport {
    total: usize,
    passed: usize,
    failed: usize,
    io_errors: usize,
    lexer_panics: usize,
    success_rate: f64,
    elapsed_secs: f64,
    files_per_sec: f64,
    failures: Vec<JsonFailure>,
    error_patterns: Vec<JsonErrorPattern>,
}

#[derive(Serialize)]
struct JsonFailure {
    path: String,
    line: usize,
    col: usize,
    message: String,
}

#[derive(Serialize)]
struct JsonErrorPattern {
    pattern: String,
    count: usize,
}

/// Render *loud* preprocessor diagnostics — errors plus selected warnings —
/// for stderr via the shared [`render_diagnostics`] renderer.
///
/// Always-loud warning codes:
/// - `PREPROC007` unresolvable include (symbol loss)
/// - `PREPROC008` unterminated include reference
/// - `PREPROC009` predefined name without a value in an `&IF` condition
/// - `PREPROC010` part of an `&IF` condition the preprocessor does not evaluate
/// - `PREPROC013` a substituted value that ends with `~`
/// - `PREPROC002` unclosed `&IF` (inline/`skip_to_eol` regressions; #65 gate)
/// - `SOURCE001` encrypted source, or an include that is encrypted (not checked)
///
/// Rendering is delegated to [`render_diagnostics`] with a [`SourceResolver`]
/// over the root file: root-file diagnostics get a `path:line:col` position and
/// a snippet; diagnostics from a nested include (a different `FileId`) render
/// without a misleading root-relative position.
fn render_preproc_diagnostics(
    path: &Path,
    root_source: &str,
    root_file_id: FileId,
    diagnostics: &[Diagnostic],
) -> String {
    // Share the surfacing rule with the collector so the two never drift (U4).
    let is_loud = oxabl_analyze::is_loud;
    let loud: Vec<Diagnostic> = diagnostics.iter().filter(|d| is_loud(d)).cloned().collect();
    if loud.is_empty() {
        return String::new();
    }
    let resolver = SourceResolver::new(root_file_id, path.display().to_string(), root_source);
    render_diagnostics(&loud, &resolver)
}

/// Surface loud, root-origin preprocessor diagnostics from the shared collector
/// to stderr via [`render_diagnostics`].
///
/// The collector already filtered to the loud set and dropped include-origin
/// diagnostics (R8), so every entry here is root-relative (root [`FileId`] is
/// [`ROOT_FILE_ID`]) and gets a concrete position + snippet.
///
/// The machine-readable side is built separately by each caller from the same
/// `collected` set, because the two clients wrap the rows differently: `check`
/// walks a tree and must attribute each row to its file, while `analyze` is
/// single-file and its envelope names the path once.
fn surface_collected_preproc(
    path: &Path,
    source: &Lines<'_>,
    collected: &CollectedDiagnostics,
    output: &mut Output,
) {
    let loud: Vec<Diagnostic> = collected
        .by_source(oxabl_analyze::DiagnosticSource::Preproc)
        .map(|c| c.diagnostic.clone())
        .collect();
    if loud.is_empty() {
        return;
    }
    let resolver = SourceResolver::with_map(
        ROOT_FILE_ID,
        path.display().to_string(),
        source.text(),
        source.map(),
    );
    output.err(render_diagnostics(&loud, &resolver));
}

/// Report how many symbols the count-gated lint rules could not fully judge,
/// and return the count for the machine-readable channel.
///
/// A file where `unused-variable`, `assigned-but-never-read` and
/// `block-var-used-outside` went partly blind should say so rather than looking
/// clean. This follows the `PREPROC007` precedent: one honest line at the true
/// cause, printed to stderr, rather than a per-site flood or a silent gap.
///
/// Deliberately *not* a diagnostic with a code — it is not a finding about the
/// source, it is a statement about coverage. And deliberately silent at zero: a
/// line that always appears is a line users learn to skip.
fn surface_unjudged_symbols(sem: &oxabl_semantic::Semantic, output: &mut Output) -> usize {
    let n = oxabl_analyze::unjudged_symbol_count(sem);
    if n > 0 {
        let plural = if n == 1 { "symbol" } else { "symbols" };
        output.err(format!(
            "note: {n} {plural} could not be fully checked — {} named inside statement forms \
             oxabl recognizes but does not model, so the unused-variable, dead-store and \
             block-variable rules stayed silent for {}.\n",
            if n == 1 { "it is" } else { "they are" },
            if n == 1 { "it" } else { "them" },
        ));
    }
    n
}

/// Say when root-fragment analysis withheld whole-unit lint questions.
///
/// This is coverage, not a finding: it never changes the exit code. The note is
/// emitted only for an explicitly analyzed `.i`, so ordinary project walks do
/// not grow a line users would learn to ignore.
fn surface_source_context(sem: &oxabl_semantic::Semantic, output: &mut Output) -> bool {
    if !sem.source_context.is_include_fragment() {
        return false;
    }
    output.err(
        "note: include fragment analyzed without an includer — unresolved local names were \
         treated as external, and unused-variable, dead-store and block-variable rules stayed silent.\n"
            .to_string(),
    );
    true
}

fn main() -> ExitCode {
    // A daemon and the client that finds it compare this, so a daemon that outlived
    // an upgrade of the binary is replaced.
    oxabl_daemon::set_build_version(env!("CARGO_PKG_VERSION"));
    // Test builds only: a test that makes this process abort or panic must not wait for
    // a click in a crash dialog.
    #[cfg(windows)]
    if oxabl_common::INJECTION_ENABLED {
        oxabl_sys::console::suppress_crash_dialogs();
    }
    // Parse CLI arguments on a known-size stack so debug builds stay safe under
    // low `ulimit -s` limits (see `deep_nesting.rs`).
    let cli = oxabl_common::stack::run(Cli::parse);
    schema_cache::install();
    index_store::install();
    // The server runs for hours: its check starts first. A command that ends
    // soon schedules its check after it has done its work.
    let after = matches!(
        cli,
        Cli::Check { .. }
            | Cli::Format { .. }
            | Cli::Fix { .. }
            | Cli::Rename { .. }
            | Cli::Build { .. }
            | Cli::Clean { .. }
    );
    if matches!(cli, Cli::Lsp) {
        self_update::schedule_if_due();
    }
    // Every command may parse ABL: give it a stack of known size, not `ulimit -s`.
    let code = oxabl_common::stack::run(|| dispatch(cli));
    oxabl_daemon::flush_index_store();
    // Test builds only: a test reads how many line tables the command built, and
    // how many programs it parsed.
    if std::env::var_os("OXABL_TEST_SOURCE_MAPS").is_some()
        && let Some(built) = SourceMap::built()
    {
        eprintln!("oxabl-test: source maps built: {built}");
    }
    // Test builds only: a test reads how much text the command lexed and parsed.
    if std::env::var_os("OXABL_TEST_LEX_PARSE").is_some()
        && let Some((lexers, lexed, _)) = oxabl_lexer::lex_counts_if_counted()
        && let Some((parses, parsed)) = oxabl_parser::parse_counts()
    {
        eprintln!(
            "oxabl-test: lexers: {lexers}, lexed bytes: {lexed}, parses: {parses}, parsed bytes: {parsed}"
        );
    }
    // Test builds only: a test reads how many schema files the command parsed.
    if std::env::var_os("OXABL_TEST_SCHEMA_PARSES").is_some()
        && let Some(parsed) = oxabl_common::schema_files_parsed()
    {
        eprintln!("oxabl-test: schema files parsed: {parsed}");
    }
    // Test builds only: a test reads how many scope records the searches read.
    if std::env::var_os("OXABL_TEST_SCOPES_READ").is_some()
        && let Some(read) = oxabl_semantic::ScopeTree::scopes_read()
    {
        eprintln!("oxabl-test: scope records read: {read}");
    }
    if std::env::var_os("OXABL_TEST_PARSES").is_some()
        && let Some(parses) = oxabl_parser::parse_count()
    {
        eprintln!("oxabl-test: parses: {parses}");
    }
    // Test builds only: what each labelled piece of work did, such as the
    // expansions of each file in the scan for `SHARED` producers.
    if std::env::var_os("OXABL_TEST_TALLY").is_some()
        && let Some(counts) = oxabl_common::test_tally::counts()
    {
        for (label, event, count) in counts {
            eprintln!("oxabl-test: tally {event} {count} {label}");
        }
    }
    if after {
        self_update::schedule_if_due();
    }
    code
}

fn dispatch(cli: Cli) -> ExitCode {
    match cli {
        Cli::Check {
            path,
            json,
            format,
            no_preprocess,
            // Accepted and ignored — preprocessing is the default now.
            preprocess: _,
            include_paths,
            schema,
            no_lint,
            no_format,
            baseline,
            update_baseline,
            ratchet,
            include_findings,
            fail_on_encrypted,
            summary,
            summary_top,
            jobs,
            watch,
            fix,
            fix_only,
        } => {
            let jobs = job_count(jobs);
            let output = format.unwrap_or(if json {
                CheckFormat::Json
            } else {
                CheckFormat::Text
            });
            if summary && matches!(output, CheckFormat::Sarif | CheckFormat::Github) {
                eprintln!("error: --summary prints text or JSON, not SARIF or annotations");
                return ExitCode::from(2);
            }
            if watch && output != CheckFormat::Text {
                eprintln!("error: --watch prints text only");
                return ExitCode::from(2);
            }
            let fix = match fix.then(|| check_fix::resolve_only(&fix_only)).transpose() {
                Ok(only) => only.map_or(FixPhase::Off, |only| {
                    FixPhase::Fixing(check_fix::Mode { only })
                }),
                Err(message) => {
                    eprintln!("error: {message}");
                    return ExitCode::from(2);
                }
            };
            let write_command = (!matches!(fix, FixPhase::Off)).then_some("oxabl check --fix .");
            let path = match project::path_or_current(path, write_command) {
                Ok(path) => path,
                Err(message) => {
                    eprintln!("error: {message}");
                    return ExitCode::from(2);
                }
            };
            if watch {
                return watch::run(&watch::Options {
                    path: &path,
                    preprocess: !no_preprocess,
                    include_paths: &include_paths,
                    schema_path: schema.as_deref(),
                    no_lint,
                    no_format,
                    include_findings,
                    fail_on_encrypted,
                    jobs,
                });
            }
            run_check(
                &path,
                output,
                // On by default (R19): the language server always preprocesses, and a
                // gate that does not would report every include-declared symbol as
                // undefined.
                !no_preprocess,
                &include_paths,
                schema.as_deref(),
                no_lint,
                no_format,
                baseline.as_deref().map(|file| BaselineArgs {
                    file,
                    update: update_baseline,
                    ratchet,
                }),
                include_findings,
                fail_on_encrypted,
                summary.then_some(summary_top as usize),
                jobs,
                fix,
            )
        }
        Cli::Conformance {
            path,
            json,
            preprocess,
            include_paths,
            debug,
            jobs,
        } => run_conformance(
            &path,
            json,
            preprocess,
            &include_paths,
            debug,
            job_count(jobs),
        ),
        Cli::Analyze {
            path,
            format,
            no_lint,
            preprocess,
            include_paths,
            schema,
        } => run_analyze(
            &path,
            &format,
            no_lint,
            preprocess,
            &include_paths,
            schema.as_deref(),
        ),
        Cli::Explain {
            file,
            json,
            calls,
            include_paths,
            schema,
        } => explain::run(&file, json, calls, &include_paths, schema.as_deref()),
        Cli::Effects(args) => effects_cmd::run(&args),
        Cli::Doc(args) => doc_cmd::run(&args),
        Cli::Unused(args) => unused_cmd::run(&args),
        Cli::Format {
            path,
            check,
            stdout,
            style,
            jobs,
        } => match project::path_or_current(path, (!check).then_some("oxabl format .")) {
            Ok(path) => run_format(&path, check, stdout, style.as_deref(), job_count(jobs)),
            Err(message) => {
                eprintln!("error: {message}");
                ExitCode::from(2)
            }
        },
        Cli::Fix {
            path,
            keyword_case,
            expand_abbreviations,
            organize_usings,
            strip_appbuilder,
            check,
            allow_unparsed,
            stdout,
            style,
            jobs,
        } => fix_cmd::run(&fix_cmd::Options {
            path: &path,
            fixes: oxabl_pipeline::KeywordFixes {
                case: keyword_case,
                abbreviations: expand_abbreviations,
            },
            organize_usings,
            strip_appbuilder,
            check,
            allow_unparsed,
            stdout,
            style: style.as_deref(),
            jobs: job_count(jobs),
        }),
        Cli::Rename {
            place,
            new_name,
            root,
            check,
        } => rename_cmd::run(&rename_cmd::Options {
            place: &place,
            new_name: &new_name,
            root: root.as_deref(),
            check,
        }),
        Cli::Lsp => {
            // A detached daemon must not inherit the editor's stdio pipes, or the
            // editor sees no EOF after this process exits.
            #[cfg(windows)]
            oxabl_sys::console::clear_stdio_inherit();
            run_lsp()
        }
        Cli::Mcp { root, allow_build } => {
            #[cfg(windows)]
            oxabl_sys::console::clear_stdio_inherit();
            mcp::run(root.as_deref(), allow_build)
        }
        Cli::DebugAdapter {
            read_pasoe: Some(instance),
            application,
            avm_instance,
            variables,
            ..
        } => run_read_pasoe(
            &instance,
            application.as_deref().unwrap_or_default(),
            avm_instance.as_deref(),
            &variables,
        ),
        Cli::DebugAdapter {
            discard_output: true,
            ..
        } => run_discard_output(),
        Cli::DebugAdapter { .. } => {
            // A process that outlives the adapter must not hold the pipes of the editor.
            #[cfg(windows)]
            oxabl_sys::console::clear_stdio_inherit();
            run_debug_adapter()
        }
        Cli::SelfUpdate {
            check,
            json,
            background,
        } => self_update::run(&self_update::Options {
            check,
            json,
            background,
        }),
        Cli::Daemon {
            workspace_root,
            idle_timeout,
            quiet_if_locked,
        } => run_daemon(&workspace_root, idle_timeout.as_deref(), quiet_if_locked),
        Cli::DotnetCatalog {
            assemblies,
            assembly_dir,
            output,
            root,
        } => dotnet_cmd::run(&dotnet_cmd::Options {
            assemblies: assemblies.as_deref(),
            assembly_dirs: &assembly_dir,
            output: output.as_deref(),
            root: root.as_deref(),
        }),
        Cli::Schema => run_schema(),
        Cli::Db { command } => schema_cmd::run(command),
        Cli::Init {
            dir,
            force,
            dry_run,
            stdout,
            from,
            profile,
            no_import,
            no_runtime_scan,
        } => init_cmd::run(&init_cmd::Options {
            dir: &dir,
            force,
            dry_run,
            stdout,
            from: from.as_deref(),
            profile: profile.as_deref(),
            no_import,
            no_runtime_scan,
        }),
        Cli::Skill { command } => skill::run(command),
        Cli::Run {
            root,
            config_overlay,
            mode,
            tool,
            print_command,
            json,
            program,
        } => run_cmd::run(run_cmd::Options {
            root: root.as_deref(),
            config_overlay: config_overlay.as_deref(),
            mode: mode.as_deref(),
            tool: tool.as_deref(),
            print_command,
            json,
            program: program.as_deref(),
        }),
        Cli::Clean {
            stale,
            remove,
            root,
            config_overlay,
            json,
        } => clean_cmd::run(clean_cmd::Options {
            stale,
            remove,
            root: root.as_deref(),
            config_overlay: config_overlay.as_deref(),
            json,
        }),
        Cli::Build {
            plan,
            probe,
            all,
            quiet,
            files,
            since,
            json,
            root,
            config_overlay,
            print_config,
            workers,
            events,
            report,
            fail_fast,
            no_cache,
            no_remote_cache,
            wait_lock,
            yield_to_newer,
            view,
            check_syntax,
            stdin,
            stop_on_stdin_eof,
            schema_drift,
            physical,
            check_delta,
            database,
            file,
        } => {
            #[cfg(windows)]
            oxabl_sys::console::clear_stdio_inherit();
            build_cmd::run(build_cmd::Options {
                plan,
                probe,
                all,
                quiet,
                files: &files,
                since,
                json,
                root: root.as_deref(),
                config_overlay: config_overlay.as_deref(),
                print_config,
                workers: workers.map(|n| n as usize),
                events,
                report: report.as_deref(),
                fail_fast,
                no_cache,
                no_remote_cache,
                wait_lock,
                yield_to_newer,
                view: if check_syntax {
                    Some("syntax")
                } else {
                    view.as_deref()
                },
                stdin,
                stop_on_stdin_eof,
                schema_drift,
                physical,
                check_delta: check_delta.as_deref(),
                database: database.as_deref(),
                file: file.as_deref(),
            })
        }
    }
}

/// The `-j` value, or the available cores when it is absent.
fn job_count(jobs: Option<u32>) -> usize {
    jobs.map_or_else(
        || std::thread::available_parallelism().map_or(1, usize::from),
        |n| n as usize,
    )
}

/// `oxabl schema`: serialize the `oxabl.toml` JSON Schema (derived from
/// `WorkspaceConfig` via `schemars`) to stdout. The build step for the VS Code
/// extension consumes this into `clients/vscode/schemas/oxabl.schema.json`.
fn run_schema() -> ExitCode {
    let schema = schemars::schema_for!(oxabl_workspace::WorkspaceConfig);
    let mut value = match serde_json::to_value(&schema) {
        Ok(v) => v,
        Err(e) => {
            eprintln!("error: json serialize: {e}");
            return ExitCode::from(6);
        }
    };
    schema_inline::inline_references(&mut value);
    // Self-document the artifact as generated. `$comment` is a standard JSON
    // Schema keyword (JSON has no comment syntax), so this is the equivalent of
    // the codegen "DO NOT EDIT" header for a JSON artifact.
    if let serde_json::Value::Object(ref mut map) = value {
        map.insert(
            "$comment".to_string(),
            serde_json::Value::String(
                "GENERATED by `oxabl schema` from the oxabl config structs — DO NOT EDIT. \
                 Regenerate with `cargo run -p oxabl -- schema`."
                    .to_string(),
            ),
        );
    }
    match serde_json::to_string_pretty(&value) {
        Ok(s) => {
            println!("{s}");
            ExitCode::SUCCESS
        }
        Err(e) => {
            eprintln!("error: json serialize: {e}");
            ExitCode::from(6)
        }
    }
}

/// Launch the stdio LSP server. A clean shutdown returns success; any protocol
/// error or an `exit` without a prior `shutdown` maps to a failing exit code.
fn run_lsp() -> ExitCode {
    match oxabl_lsp::run() {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            eprintln!("oxabl lsp: {e}");
            ExitCode::FAILURE
        }
    }
}

/// Prints the agent that `oxabl_dap::pasoe` reads, as JSON, for a client that shows it before it
/// starts the adapter. The exit code is 2 with a message on the standard error when the file
/// cannot be read as the agent of the application.
fn run_read_pasoe(
    instance: &Path,
    application: &str,
    avm_instance: Option<&str>,
    variables: &[String],
) -> ExitCode {
    let mut named = std::collections::BTreeMap::new();
    for variable in variables {
        let Some((name, value)) = variable.split_once('=') else {
            eprintln!("oxabl debug-adapter: --variable wants NAME=VALUE, not {variable}");
            return ExitCode::from(2);
        };
        named.insert(name.to_string(), value.to_string());
    }
    let request = oxabl_dap::pasoe::Request {
        instance,
        application,
        avm_instance,
        variables: &named,
        expect_sha256: None,
        expect_parameter_files: None,
    };
    match oxabl_dap::pasoe::resolve(&request) {
        Ok(agent) => match serde_json::to_string(&agent) {
            Ok(json) => {
                println!("{json}");
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("oxabl debug-adapter: {error}");
                ExitCode::from(2)
            }
        },
        Err(error) => {
            eprintln!("oxabl debug-adapter: {error}");
            ExitCode::from(2)
        }
    }
}

fn run_discard_output() -> ExitCode {
    match std::io::copy(&mut std::io::stdin().lock(), &mut std::io::sink()) {
        Ok(_) => ExitCode::SUCCESS,
        Err(_) => ExitCode::FAILURE,
    }
}

fn run_debug_adapter() -> ExitCode {
    let input = std::io::BufReader::new(std::io::stdin());
    if oxabl_dap::serve(input, std::io::stdout()) {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    }
}

/// Launch the shared daemon on the local endpoint registered for `workspace_root` (a
/// Unix socket, or a named pipe on Windows).
///
/// This is an umbrella subcommand, like `oxabl lsp`. It uses the same executable
/// discovery that editor clients already have, so clients do not need to locate a
/// second binary.
fn run_daemon(
    workspace_root: &Path,
    idle_timeout: Option<&str>,
    quiet_if_locked: bool,
) -> ExitCode {
    // A daemon has no console, and nobody would click away the dialog that a crash
    // shows: it must fail with an exit code instead.
    #[cfg(windows)]
    oxabl_sys::console::suppress_crash_dialogs();
    let idle_timeout = match daemon_idle_timeout(idle_timeout) {
        Ok(timeout) => timeout,
        Err(error) => {
            eprintln!("oxabl daemon: {error}");
            return ExitCode::FAILURE;
        }
    };
    let mut listener = match oxabl_daemon::Listener::bind(workspace_root) {
        Ok(listener) => listener,
        Err(error) => {
            let locked = oxabl_daemon::listener::is_start_lock_held(&error);
            if !(locked && quiet_if_locked) {
                eprintln!("oxabl daemon: {error}");
            }
            if locked {
                return ExitCode::from(oxabl_daemon::listener::EXIT_START_LOCK_HELD);
            }
            return ExitCode::FAILURE;
        }
    };
    // From here the daemon may outlive the process that started it and reads its
    // stderr. It holds the start lock, so the log of the root is its own.
    if let Err(error) = oxabl_daemon::exit_log::start(listener.workspace_root()) {
        eprintln!("oxabl daemon: it keeps no log: {error}");
    }
    if let Err(error) = oxabl_daemon::stderr::watch() {
        eprintln!("oxabl daemon: stderr is not watched for a closed reader: {error}");
    }
    listener.set_idle_timeout(idle_timeout);
    let dispatch = std::sync::Arc::new(oxabl_daemon::default_dispatch());
    let host = std::sync::Arc::new(oxabl_daemon::SessionHost::new());
    let serve = std::sync::Arc::new(
        move |connection: &lsp_server::Connection, host: &oxabl_daemon::SessionHost| {
            let Ok(first) = connection.receiver.recv() else {
                return;
            };
            match first {
                lsp_server::Message::Request(request) if request.method == "initialize" => {
                    if let Err(error) = oxabl_lsp::serve_with_first(
                        connection,
                        oxabl_lsp::debounce::DEFAULT_WINDOW,
                        request,
                        host.clone(),
                    ) {
                        // A closed stderr must not end the other clients' sessions.
                        oxabl_daemon::stderr::log(&format!(
                            "oxabl daemon: LSP client failed: {error}"
                        ));
                    }
                }
                first => {
                    oxabl_daemon::serve_with_first(connection, &dispatch, host, first);
                }
            }
        },
    );
    match listener.accept_loop_with(serve, host) {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            oxabl_daemon::stderr::log(&format!("oxabl daemon: {error}"));
            ExitCode::FAILURE
        }
    }
}

/// The idle timeout from `--idle-timeout`, else from the environment, else the default.
/// A value that does not parse is an error, not the default.
fn daemon_idle_timeout(flag: Option<&str>) -> Result<Option<std::time::Duration>, String> {
    if let Some(value) = flag {
        return oxabl_daemon::parse_idle_timeout(value)
            .map_err(|error| format!("--idle-timeout: {error}"));
    }
    match std::env::var(oxabl_daemon::IDLE_TIMEOUT_VARIABLE) {
        Ok(value) => oxabl_daemon::parse_idle_timeout(&value)
            .map_err(|error| format!("{}: {error}", oxabl_daemon::IDLE_TIMEOUT_VARIABLE)),
        Err(std::env::VarError::NotPresent) => Ok(Some(oxabl_daemon::DEFAULT_IDLE_TIMEOUT)),
        Err(std::env::VarError::NotUnicode(_)) => Err(format!(
            "{}: the value is not UTF-8",
            oxabl_daemon::IDLE_TIMEOUT_VARIABLE
        )),
    }
}

/// Resolve a `--style` value to a [`StyleGuide`] (KTD2): a known preset name
/// first, otherwise a path to a `.toml` file. Anything that is neither is a
/// hard usage error — an unresolvable style never silently falls back.
fn resolve_style_arg(value: &str) -> Result<StyleGuide, String> {
    if let Some(guide) = StyleGuide::from_preset_name(value) {
        return Ok(guide);
    }
    let content = std::fs::read_to_string(value).map_err(|e| {
        format!("--style `{value}` is not a known preset (oestandards, consultingwerk) and cannot be read as a file: {e}")
    })?;
    StyleGuide::from_toml(&content)
        .map_err(|e| format!("--style `{value}`: invalid style TOML: {e}"))
}

/// The message of a configuration the run could not use, if any: an
/// `oxabl.toml`, which is then discarded whole, or a classes file. The command
/// line stops on both, because it would run with settings the user did not write.
/// `oxabl lsp` warns, and for a classes file applies the rest.
fn config_error(warnings: &[ConfigWarning]) -> Option<&str> {
    warnings.iter().find_map(|w| match w {
        ConfigWarning::Config(msg) | ConfigWarning::Classes(msg) => Some(msg.as_str()),
        _ => None,
    })
}

/// The channels of a `check` run: what `[workspace.features]` and `--no-format`
/// leave on.
struct Channels {
    diagnostics: bool,
    format: bool,
}

/// Which channels `check` runs, or why it must not run at all.
///
/// A gate that checks nothing must never pass, so a run with no channel left is
/// an error. `--no-lint` does not count as a channel off: it filters the
/// reported set and the parse and semantic findings still gate.
fn check_channels(features: FeaturesConfig, no_format: bool) -> Result<Channels, String> {
    let channels = Channels {
        diagnostics: features.diagnostics,
        format: features.format && !no_format,
    };
    if channels.diagnostics || channels.format {
        return Ok(channels);
    }
    let cause = if features.format {
        "[workspace.features] turns diagnostics off in oxabl.toml and --no-format turns the \
         format check off"
    } else {
        "[workspace.features] turns diagnostics and formatting off in oxabl.toml"
    };
    Err(format!("{cause}, so there is nothing to check"))
}

/// One stderr note for each feature `[workspace.features]` turns off, so a clean
/// run is not read as a run that checked it.
fn note_disabled_features(features: FeaturesConfig) {
    if !features.diagnostics {
        eprintln!("note: diagnostics are off in oxabl.toml ([workspace.features]); not checked");
    }
    if !features.format {
        eprintln!("note: formatting is off in oxabl.toml ([workspace.features]); not checked");
    }
}

/// What `format` and `fix` read before they touch a file: the resolved
/// configuration and the files to work on. `done` finishes the sentence "nothing
/// was ..." when `[workspace.features]` turns formatting off.
///
/// An error is the exit code of the run, with the message already printed.
fn style_run_inputs(
    path: &Path,
    style: Option<&str>,
    stdout: bool,
    done: &str,
) -> Result<(PipelineConfig, Vec<PathBuf>), ExitCode> {
    // Resolve the style once, up front (KTD1/KTD2). An unresolvable --style is a
    // usage error (exit 2) before any file is touched.
    let cli_style = match style {
        Some(s) => match resolve_style_arg(s) {
            Ok(guide) => Some(guide),
            Err(msg) => {
                eprintln!("error: {msg}");
                return Err(ExitCode::from(2));
            }
        },
        None => None,
    };

    // Style is the *only* surface this command has (D2), so the resolution is the
    // schema-free one: a `.df` that would not load is a problem `format` cannot
    // act on, and printing a `warning: schema:` line about it — on the command
    // most likely to be wired to save-on-write — is noise, not information.
    //
    // `--style` names a whole guide, so it leaves nothing in `oxabl.toml` for the
    // run to need: it short-circuits discovery entirely rather than resolving a
    // config only to override it. That is what makes `--style` work in a tree
    // whose `oxabl.toml` cannot be parsed. Without it, a config the run cannot use
    // is a config error (exit 2), as for `check`: `--check` answers a pass/fail
    // question, and a write would reformat the tree in a style nobody chose.
    //
    // The source encoding is the exception: `--style` still has to read the files
    // the way the tree is stored, so it takes the encoding from the config and
    // stays silent about a config it otherwise ignores.
    let (config, warnings) = match cli_style {
        Some(style) => {
            let (configured, _) =
                PipelineConfig::resolve_style_only(path, &ConfigOverrides::from_environment());
            let config = PipelineConfig {
                style,
                decoding: configured.decoding,
                config_root: configured.config_root,
                ..PipelineConfig::default()
            };
            (config, Vec::new())
        }
        None => PipelineConfig::resolve_style_only(path, &ConfigOverrides::from_environment()),
    };
    if let Some(msg) = config_error(&warnings) {
        eprintln!("error: {msg}");
        return Err(ExitCode::from(2));
    }
    // `--style` skips `oxabl.toml`, so the switch it holds does not apply.
    if !config.features.format {
        eprintln!(
            "error: formatting is off in oxabl.toml ([workspace.features] format = false); \
             nothing was {done}"
        );
        return Err(ExitCode::from(2));
    }
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }

    // Discovery through the shared walker (exit 2 on path-not-found / no ABL
    // files, matching `check`).
    let files = match discover_path_in_excluding(
        path,
        &config.root_extensions,
        config.exclude_root(path),
        &config.source_excludes,
    ) {
        Ok(files) => files,
        Err(e) => {
            eprintln!("error: {e}");
            return Err(ExitCode::from(2));
        }
    };
    if files.is_empty() {
        eprintln!("error: no ABL files found in {}", path.display());
        return Err(ExitCode::from(2));
    }

    // --stdout is single-file only; a directory + --stdout is a usage error.
    if stdout && path.is_dir() {
        eprintln!("error: --stdout requires a single file, not a directory");
        return Err(ExitCode::from(2));
    }

    Ok((config, files))
}

/// `oxabl format`: resolve configuration once, then render the shared
/// [`FormatPipeline`]'s decision for each discovered file per the selected mode.
///
/// This function formats nothing itself (R12): it reads bytes, hands them to the
/// pipeline, and acts on the [`FormatOutcome`](oxabl_pipeline::FormatOutcome) —
/// the same handle `oxabl check` drives for its drift channel, which is what
/// stops the two from disagreeing about whether a file conforms.
///
/// # The per-mode exit-code contract
///
/// Three rules, unchanged:
///
/// * **`--check` exits 1 if any file would change**, and writes nothing. Drift is
///   the *only* thing that mode reports, so this is its whole product.
/// * **A did-not-format outcome is neutral in every mode.** The formatter
///   declining is expected behavior on some inputs (parse errors above all), not a
///   failure of the command: the file is left byte-for-byte unchanged, the reason
///   goes to stderr, and the exit code does not move. This is deliberately unlike
///   `check`, which treats a *contained panic* — an oxabl bug rather than a
///   property of the input — as a failure; here even that stays neutral, because
///   `format`'s job is to leave unformattable files alone and one such file must
///   never fail a batch reformat.
/// * **Only [`Reformatted`](oxabl_pipeline::FormatOutcome::Reformatted) writes.**
///   No other arm carries bytes, so no arm can leave a half-written file.
///
/// I/O failure — a file that cannot be read or written — is the one non-usage
/// failure, and it counts in both modes.
///
/// Files are formatted on `jobs` threads and reported in file order. Each
/// discovered file is a distinct file, so no two threads write the same one.
fn run_format(
    path: &Path,
    check: bool,
    stdout: bool,
    style: Option<&str>,
    jobs: usize,
) -> ExitCode {
    let (config, files) = match style_run_inputs(path, style, stdout, "formatted") {
        Ok(inputs) => inputs,
        Err(code) => return code,
    };

    // Built from the resolved style and nothing else, so it cannot see expanded
    // macro text however this run is configured (R4/KTD4) — the formatter's spans
    // must be real byte offsets into the bytes on disk.
    let pipeline = FormatPipeline::new(config.style.clone());
    let reader = source_note::file_system(&config, path);

    let mut any_would_change = false;
    let mut any_io_error = false;
    in_task_order(
        jobs.min(files.len()),
        &files,
        (),
        || (),
        |(), file| format_one(&pipeline, &reader, file, check, stdout),
        |formatted| {
            eprint!("{}", formatted.messages);
            any_would_change |= formatted.would_change;
            any_io_error |= formatted.io_error;
            let written = formatted.stdout.map(|bytes| {
                bytes.and_then(|bytes| std::io::Write::write_all(&mut std::io::stdout(), &bytes))
            });
            if let Some(Err(e)) = written {
                eprintln!("error: cannot write {}: {e}", formatted.file.display());
                any_io_error = true;
            }
        },
    );

    if check {
        // Exit 0 iff no file would change and none failed to read.
        if any_would_change || any_io_error {
            ExitCode::from(1)
        } else {
            ExitCode::SUCCESS
        }
    } else if any_io_error {
        // Write/stdout: I/O failure is the only non-usage failure.
        ExitCode::from(1)
    } else {
        ExitCode::SUCCESS
    }
}

/// One file's `format` result, reported by the calling thread.
struct FormattedFile<'a> {
    file: &'a Path,
    /// The stderr lines for this file.
    messages: String,
    /// The bytes `--stdout` prints, or why they could not be encoded.
    stdout: Option<std::io::Result<Vec<u8>>>,
    would_change: bool,
    io_error: bool,
}

/// Read, format and (in write mode) rewrite one file for `run_format`.
fn format_one<'a>(
    pipeline: &FormatPipeline,
    reader: &EncodedFileSystem,
    file: &'a Path,
    check: bool,
    stdout: bool,
) -> FormattedFile<'a> {
    use std::fmt::Write as _;
    let mut result = FormattedFile {
        file,
        messages: String::new(),
        stdout: None,
        would_change: false,
        io_error: false,
    };
    let messages = &mut result.messages;
    let stored = match reader.read_file(file) {
        Ok(stored) => stored,
        Err(e) if oxabl_workspace::is_encrypted(&e) => {
            // Never rewritten. `--stdout` still hands back the file as it is.
            let _ = writeln!(messages, "{}: {e}", file.display());
            if stdout {
                result.stdout = Some(std::fs::read(file));
            }
            return result;
        }
        Err(e) => {
            let _ = writeln!(messages, "error: cannot read {}: {e}", file.display());
            result.io_error = true;
            return result;
        }
    };
    let source = &stored.text;
    // A `.df` file named on the command line takes the formatter of the schema
    // crate; a walk of a directory never finds one (`root_extensions`).
    let df = is_df_file(file);
    let outcome = (!df).then(|| pipeline.format(source));
    let (df_text, df_note) = if df {
        format_df_text(source, &stored)
    } else {
        (None, None)
    };
    let output = match &outcome {
        Some(outcome) => outcome.output(),
        None => df_text.as_deref(),
    };
    if let Some(formatted) = output {
        write_formatted(&mut result, &stored, formatted, check, stdout);
        return result;
    }
    let note = match &outcome {
        // A contained panic keeps its own wording — the reason alone reads as
        // an ordinary refusal, and an oxabl bug should not (R5).
        Some(outcome) => outcome.not_formatted().map(|not_formatted| {
            if not_formatted.is_internal_panic() {
                format!(
                    "internal panic while formatting; left unchanged ({})",
                    not_formatted.reason()
                )
            } else {
                not_formatted.reason().to_string()
            }
        }),
        None => df_note,
    };
    // Unchanged or a refusal: nothing to write in any mode, and --stdout still
    // emits the original bytes so a pipeline never loses the file.
    if let Some(note) = note {
        let _ = writeln!(result.messages, "{}: {note}", file.display());
    }
    if stdout {
        result.stdout = Some(encode_stored(&stored, source));
    }
    result
}

/// What `format` does with the text of a file that changed: says it would
/// (`--check`), hands it back (`--stdout`) or writes it in place.
fn write_formatted(
    result: &mut FormattedFile<'_>,
    stored: &oxabl_workspace::DecodedSource,
    formatted: &str,
    check: bool,
    stdout: bool,
) {
    use std::fmt::Write as _;
    let file = result.file;
    // A file that `oxabl format` cannot write is no drift in check mode: its
    // refusal is reported as the write mode reports it.
    if check && stored.encode(formatted).is_ok() {
        let _ = writeln!(result.messages, "{}: would reformat", file.display());
        result.would_change = true;
    } else if stdout {
        result.stdout = Some(encode_stored(stored, formatted));
    } else if let Err(e) = stored.encode(formatted).and_then(|bytes| match check {
        true => Ok(()),
        false => write_atomic(file, &bytes),
    }) {
        let _ = writeln!(
            result.messages,
            "error: cannot write {}: {e}",
            file.display()
        );
        result.io_error = true;
    }
}

/// `text` in the encoding that `stored` was read in.
fn encode_stored(stored: &oxabl_workspace::DecodedSource, text: &str) -> std::io::Result<Vec<u8>> {
    let mut bytes = Vec::new();
    write_stored(stored, text, &mut bytes).map(|()| bytes)
}

/// The formatted text of a `.df` file and, when there is none, why: a text with
/// a parse error is left as it is, and a refusal says what it would change.
fn format_df_text(
    source: &str,
    stored: &oxabl_workspace::DecodedSource,
) -> (Option<String>, Option<String>) {
    match oxabl_schema::format_df(source) {
        oxabl_schema::DfFormat::Formatted(text) => {
            // The count of the trailer is of the bytes of the file as stored.
            let bytes = |part: &str| stored.encode(part).map_or(part.len(), |bytes| bytes.len());
            let text = oxabl_schema::recount_trailer(&text, bytes);
            // A file in another encoding can have the count already: no change.
            ((text != source).then_some(text), None)
        }
        oxabl_schema::DfFormat::Unchanged => (
            None,
            oxabl_schema::df_parse_problem(source).map(|why| format!("not formatted: {why}")),
        ),
        oxabl_schema::DfFormat::Refused(why) => (None, Some(format!("not formatted: {why}"))),
    }
}

/// `oxabl check`'s machine-readable report — **two findings keys**, not one
/// merged array (KTD7).
///
/// `diagnostics` is span-anchored; `format` is a per-file boolean rolled up into
/// a path list plus its total. Merging them would mean synthesizing a span for a
/// fact that has none, so they stay apart here exactly as they do in the text
/// output.
///
/// `version` is bumped when a key's meaning changes, so a consumer can pin. The
/// remaining keys are deliberately *not* findings:
///
/// * `preproc` — the loud `PREPROC007`-family coverage warnings, same channel
///   and same key name `analyze`'s envelope gives them. They never move the exit
///   code. Rows carry a `path` like the findings do (D1): `check` walks a tree,
///   and without one, N files missing the same include produced N entries a
///   consumer could not tell apart.
/// * `unjudged_symbols` — the count-gated rules' coverage note (R26). Also never
///   moves the exit code.
/// * `failures` — per-file internal failures (an unreadable file, or a contained
///   panic). These *do* move the exit code to 1 (R24), and they get their own key
///   rather than a fabricated diagnostic: without it a contained panic would be
///   machine-indistinguishable from an unused variable, which would undo the
///   loud-diagnosis posture the panic guards exist for.
#[derive(Serialize)]
struct CheckJsonReport {
    version: u32,
    files_checked: usize,
    /// Include files (`.i`) of a walked directory that were checked for
    /// context-free rules, and are not in `files_checked`. Omitted when none
    /// was, so ordinary walks keep their JSON.
    #[serde(skip_serializing_if = "is_zero")]
    include_files_checked: usize,
    /// How many roots were encrypted and so not checked; they are not in
    /// `files_checked`. Omitted when none was.
    #[serde(skip_serializing_if = "is_zero")]
    encrypted_files: usize,
    /// How many roots reach encrypted source, so every finding of theirs is
    /// withheld; they are not in `files_checked` either. Omitted when none did.
    #[serde(skip_serializing_if = "is_zero")]
    withheld_files: usize,
    /// Whether lint findings are reported (`false` under `--no-lint`), so an
    /// empty `diagnostics` cannot be misread as "clean". The pipeline itself runs
    /// either way — parse and semantic diagnostics are never suppressed (A1).
    lint_enabled: bool,
    diagnostics: Vec<CheckJsonDiagnostic>,
    /// Whether the format channel ran at all (`false` under `--no-format`).
    format_enabled: bool,
    format: CheckJsonFormat,
    preproc: Vec<CheckJsonDiagnostic>,
    unjudged_symbols: usize,
    /// Explicit include-fragment roots whose whole-unit lint rules were
    /// withheld. Omitted for ordinary walks to keep their JSON stable.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    fragment_roots: Vec<String>,
    /// Findings in an include, each for one root's compilation unit. Present only
    /// with `--include-findings` and when there are any; they count toward the
    /// exit code.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    include_diagnostics: Vec<CheckJsonIncludeFinding>,
    failures: Vec<CheckJsonFailure>,
    /// Present only with `--baseline`; `diagnostics` then holds new findings
    /// only.
    #[serde(skip_serializing_if = "Option::is_none")]
    baseline: Option<baseline::Report>,
    /// Present only with `--summary`.
    #[serde(skip_serializing_if = "Option::is_none")]
    summary: Option<CheckJsonSummary>,
    /// Present only with `--fix`: the files that were written and the files
    /// that were not.
    #[serde(skip_serializing_if = "Option::is_none")]
    fix: Option<check_fix::JsonReport>,
}

/// One lint finding, carrying the pipeline's **byte** span and, when the span is
/// root-origin, the derived line/column.
///
/// Both representations are present because they answer different questions and
/// have different owners: `span` is the pipeline's own coordinate space (KTD5),
/// which is what a cross-client parity test must compare, while `start`/`end`
/// are this client's rendering of it through the shared position helper (R13).
/// A diagnostic belonging to an *include* file has no honest position in the
/// root buffer, so those two are omitted rather than fabricated — the same rule
/// the text renderer applies.
#[derive(Serialize)]
struct CheckJsonDiagnostic {
    path: String,
    code: String,
    severity: &'static str,
    source: &'static str,
    message: String,
    /// The remediation line, when the finding carries one. Present since
    /// version 3: `undefined-symbol` reporting a name absent from the configured
    /// search paths puts the whole fix in its help line, and a JSON consumer that
    /// could not see it would be reading half a diagnostic.
    #[serde(skip_serializing_if = "Option::is_none")]
    help: Option<String>,
    span: CheckJsonSpan,
    #[serde(skip_serializing_if = "Option::is_none")]
    start: Option<CheckJsonPosition>,
    #[serde(skip_serializing_if = "Option::is_none")]
    end: Option<CheckJsonPosition>,
    /// The related locations of the finding, such as the statement that may
    /// give a variable `?`. Present since version 4, when there are any.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    related: Vec<CheckJsonRelated>,
    /// The checked files that include this file, for a finding in an include.
    /// Present since version 5. The baseline key does not read it.
    #[serde(skip_serializing_if = "Option::is_none")]
    includers: Option<CheckJsonIncluders>,
    /// The quick fixes of the finding, preferred first. Present since version
    /// 6, when there are any. The baseline key does not read it.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    fixes: Vec<CheckJsonFix>,
    /// The `partialFingerprints` value of `--format sarif`.
    #[serde(skip)]
    fingerprint: Option<String>,
}

/// A quick fix of a finding: edits that remove it.
#[derive(Serialize)]
struct CheckJsonFix {
    title: String,
    preferred: bool,
    edits: Vec<CheckJsonEdit>,
}

/// One edit of a fix, in the coordinates of a diagnostic row. An empty span is
/// an insertion.
#[derive(Serialize)]
struct CheckJsonEdit {
    path: String,
    span: CheckJsonSpan,
    start: CheckJsonPosition,
    end: CheckJsonPosition,
    new_text: String,
}

/// A related location of a finding, in the file that holds it: the checked
/// file or an include. `start` and `end` are omitted when that file cannot be
/// read.
#[derive(Serialize)]
struct CheckJsonRelated {
    path: String,
    message: String,
    span: CheckJsonSpan,
    #[serde(skip_serializing_if = "Option::is_none")]
    start: Option<CheckJsonPosition>,
    #[serde(skip_serializing_if = "Option::is_none")]
    end: Option<CheckJsonPosition>,
}

/// A source text and its line table. The table is built on first use, once,
/// and every finding and label that points into the text shares it, so a
/// report is linear in its findings.
struct Lines<'a> {
    text: Cow<'a, str>,
    map: OnceCell<SourceMap>,
}

impl<'a> Lines<'a> {
    fn new(text: impl Into<Cow<'a, str>>) -> Rc<Self> {
        Rc::new(Lines {
            text: text.into(),
            map: OnceCell::new(),
        })
    }

    fn text(&self) -> &str {
        &self.text
    }

    fn map(&self) -> &SourceMap {
        self.map.get_or_init(|| SourceMap::new(&self.text))
    }
}

/// A file that labels may point into: its id, display path, and text when
/// known.
type LabelFile<'a> = (FileId, String, Option<Rc<Lines<'a>>>);

/// The label files of an analysis, with their paths spelled from `root`.
fn label_files<'a>(root: &str, files: &'a [oxabl_analyze::LabelFile]) -> Vec<LabelFile<'a>> {
    files
        .iter()
        .map(|f| {
            let text = f.text.as_deref().map(Lines::new);
            (f.file, display_path::spell(&f.path, root), text)
        })
        .collect()
}

/// The files a finding's labels may point into, each with its display path
/// and text when known.
struct LabelPlaces<'a> {
    files: Vec<LabelFile<'a>>,
}

impl<'a> LabelPlaces<'a> {
    /// The places of a finding in the text `own` (`None` when it cannot be
    /// read), and of `labels`, in the text the analysis read.
    fn new(own: LabelFile<'a>, labels: &[LabelFile<'a>]) -> Self {
        let own_file = own.0;
        let mut files = vec![own];
        files.extend(labels.iter().filter(|f| f.0 != own_file).cloned());
        LabelPlaces { files }
    }

    /// The text-mode resolver, whose own file is the first.
    fn resolver(&self) -> SourceResolver<'_> {
        let (file, path, lines) = &self.files[0];
        let mut resolver = match lines {
            Some(lines) => SourceResolver::with_map(*file, path.clone(), lines.text(), lines.map()),
            None => SourceResolver::new(FileId::UNKNOWN, path.clone(), ""),
        };
        for (file, path, lines) in &self.files[1..] {
            resolver =
                resolver.with_file_map(*file, path.clone(), lines.as_deref().map(Lines::map));
        }
        resolver
    }

    fn rows(&self, d: &Diagnostic) -> Vec<CheckJsonRelated> {
        d.labels
            .iter()
            .filter_map(|label| {
                let (_, path, lines) = self.files.iter().find(|(f, ..)| *f == label.span.file)?;
                let resolved = lines
                    .as_deref()
                    .map(|lines| position::resolve_file_span(lines.map(), &label.span));
                Some(CheckJsonRelated {
                    path: path.clone(),
                    message: label.message.clone(),
                    span: CheckJsonSpan {
                        start: label.span.span.start,
                        end: label.span.span.end,
                    },
                    start: resolved.map(|r| r.start.into()),
                    end: resolved.map(|r| r.end.into()),
                })
            })
            .collect()
    }
}

/// The programs of the run that include a file: how many, and the first few as
/// `path:line` of the `{...}` site that brings the include in, sorted by path
/// then line. The count is of the files that this run checked, so a program
/// outside the checked tree is not in it.
#[derive(Serialize, Clone, Default)]
struct CheckJsonIncluders {
    count: usize,
    first: Vec<String>,
    /// The checked programs whose includes are not known, so `count` is a
    /// lower bound. Omitted when it is 0.
    #[serde(skip_serializing_if = "is_zero")]
    unknown: usize,
}

/// Counts of a run's findings, for `--summary`.
#[derive(Serialize)]
struct CheckJsonSummary {
    findings: usize,
    /// How many files have a finding. `by_file` lists only the first few.
    files: usize,
    by_rule: Vec<CheckJsonRuleCount>,
    by_file: Vec<CheckJsonFileCount>,
    /// Present only with `--baseline`.
    #[serde(skip_serializing_if = "Option::is_none")]
    baselined: Option<CheckJsonBaselined>,
}

/// The findings that a baseline records, for a team that works through them.
#[derive(Serialize)]
struct CheckJsonBaselined {
    findings: usize,
    /// How many directories have one. `by_directory` lists only the first few.
    directories: usize,
    by_rule: Vec<CheckJsonRuleCount>,
    by_directory: Vec<CheckJsonFileCount>,
}

impl CheckJsonBaselined {
    fn new(recorded: &baseline::Recorded, top: usize) -> Self {
        CheckJsonBaselined {
            findings: recorded.by_rule.values().sum(),
            directories: recorded.by_directory.len(),
            by_rule: ranked(&recorded.by_rule)
                .into_iter()
                .map(|(code, count)| CheckJsonRuleCount { code, count })
                .collect(),
            by_directory: ranked(&recorded.by_directory)
                .into_iter()
                .take(top)
                .map(|(path, count)| CheckJsonFileCount { path, count })
                .collect(),
        }
    }
}

/// The rows of a count table, the largest first and then by name.
fn ranked(
    counts: impl IntoIterator<Item = (impl AsRef<str>, impl std::borrow::Borrow<usize>)>,
) -> Vec<(String, usize)> {
    let mut rows: Vec<(String, usize)> = counts
        .into_iter()
        .map(|(name, count)| (name.as_ref().to_string(), *count.borrow()))
        .collect();
    rows.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
    rows
}

#[derive(Serialize)]
struct CheckJsonRuleCount {
    code: String,
    count: usize,
}

#[derive(Serialize)]
struct CheckJsonFileCount {
    path: String,
    count: usize,
}

/// One finding in an include, as a result for one root's compilation unit.
///
/// `path` is the physical include file and `span`/`start`/`end` are in its own
/// bytes. `root` is the checked file whose expansion produced it, which is what
/// separates this from a claim about the workspace: a declaration unused here
/// can be read by another root. `scope` says so in the data.
#[derive(Serialize)]
struct CheckJsonIncludeFinding {
    path: Arc<str>,
    root: Arc<str>,
    scope: &'static str,
    code: String,
    severity: &'static str,
    source: &'static str,
    message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    help: Option<String>,
    span: CheckJsonSpan,
    #[serde(skip_serializing_if = "Option::is_none")]
    start: Option<CheckJsonPosition>,
    #[serde(skip_serializing_if = "Option::is_none")]
    end: Option<CheckJsonPosition>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    related: Vec<CheckJsonRelated>,
    expansions: Vec<CheckJsonExpansion>,
}

/// One expansion of the include that produced a finding.
#[derive(Serialize)]
struct CheckJsonExpansion {
    /// This expansion's place among the root's expansions of that file, from 1.
    occurrence: u32,
    occurrences: u32,
    /// Root first. Each step is a file and the reference that included it.
    chain: Vec<CheckJsonChainStep>,
}

#[derive(Serialize)]
struct CheckJsonChainStep {
    path: Arc<str>,
    /// The reference, in the bytes of the file that wrote it. Omitted when the
    /// reference sits in `{&name}` substitution text.
    #[serde(skip_serializing_if = "Option::is_none")]
    site: Option<CheckJsonSpan>,
    #[serde(skip_serializing_if = "Option::is_none")]
    line: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    column: Option<usize>,
}

#[derive(Serialize)]
struct CheckJsonSpan {
    start: u32,
    end: u32,
}

#[derive(Serialize)]
struct CheckJsonPosition {
    byte: u32,
    line: usize,
    column: usize,
}

impl From<position::Position> for CheckJsonPosition {
    fn from(p: position::Position) -> Self {
        CheckJsonPosition {
            byte: p.byte,
            line: p.line,
            column: p.column,
        }
    }
}

/// The format channel: the drifting paths, with the count as a trailing total
/// (R14). A count alone would force a second `format --check` run just to learn
/// *which* files, which is the friction a single gate exists to remove.
#[derive(Serialize)]
struct CheckJsonFormat {
    drifted: Vec<String>,
    drifted_count: usize,
}

/// A per-file internal failure: the walk reported it and kept going (R24).
#[derive(Serialize)]
struct CheckJsonFailure {
    path: String,
    reason: String,
}

/// Which phase of `oxabl check --fix` a run is.
enum FixPhase {
    /// No `--fix`.
    Off,
    /// The fix phase: analyse, apply the fixes of each file, write what can be
    /// written, and print nothing.
    Fixing(check_fix::Mode),
    /// The run after the fix phase, over the files as they are now. It reports
    /// what the fix phase did.
    Fixed(check_fix::Report),
}

/// `oxabl check`: lint every discovered file and report formatting drift, in two
/// channels (R14, KTD7).
///
/// Everything here is a *render* of the shared pipelines — this function
/// tokenizes nothing, parses nothing, and collects nothing itself (R12). File
/// discovery goes through the shared walker, configuration is resolved **once**
/// up front rather than per file, and the two pipelines are stood up once and
/// reused across the walk.
///
/// # Streams
///
/// Findings — the command's product — go to **stdout**, and `--json` replaces
/// them there with the report document. The two coverage channels
/// (`PREPROC007`-family preprocessor warnings, and the unjudged-symbol note) go
/// to **stderr** in both modes, which is exactly how `analyze` splits them: they
/// qualify the run rather than being results of it.
///
/// A run with nothing to report prints a one-line summary naming the file count
/// instead of nothing at all (D5), so a pass is distinguishable from a path that
/// silently matched almost nothing. Text mode only — `--json` carries the same
/// count as `files_checked`.
///
/// # A per-file failure never aborts the walk (R24)
///
/// A file that cannot be read, or whose analysis hits a contained panic, is
/// reported against that path and the walk continues to the remaining files —
/// the same posture `format` already takes. It counts toward exit 1 and never
/// toward `analyze`'s exit 4: `analyze` is single-file, so aborting is right
/// there and wrong here.
///
/// The lint run therefore goes through [`LintPipeline::run`], the *guarded*
/// composition, rather than the raw `expand`/`collect` phases. Those two are
/// unguarded on purpose so the language server's cancellation can travel as an
/// unwind; a non-incremental caller like this one wants the guard, and it is
/// what makes "report and continue" possible at all.
#[allow(clippy::too_many_arguments)]
fn run_check(
    path: &Path,
    output: CheckFormat,
    preprocess: bool,
    include_paths: &[PathBuf],
    schema_path: Option<&Path>,
    no_lint: bool,
    no_format: bool,
    baseline_file: Option<BaselineArgs<'_>>,
    include_findings: bool,
    fail_on_encrypted: bool,
    summary: Option<usize>,
    jobs: usize,
    fix: FixPhase,
) -> ExitCode {
    let (fixing, fixed) = match fix {
        FixPhase::Off => (None, None),
        FixPhase::Fixing(mode) => (Some(mode), None),
        FixPhase::Fixed(report) => (None, Some(report)),
    };
    let mut fixed = fixed;
    // Every format but text is made from the JSON report.
    let json_output = output != CheckFormat::Text;
    // Config once, not once per file: a resolution reads `oxabl.toml` and every
    // `.df` it names, so doing it inside the loop would re-parse the schema for
    // every file in the tree.
    let overrides = ConfigOverrides {
        include_paths: include_paths.to_vec(),
        schema_path: schema_path.map(Path::to_path_buf),
        style: None,
        ..ConfigOverrides::from_environment()
    };
    let (config, warnings) = PipelineConfig::resolve(path, &overrides);

    // An `oxabl.toml` the resolver could not use is a **config error**, exit 2.
    //
    // `ConfigWarning::Config` means the whole file was discarded, so the run would
    // proceed on defaults — and defaults are not what the user wrote. A dropped
    // `[workspace.lint]` table takes every `off` with it, so the gate reports
    // findings for rules the project switched off, and reports them under a green
    // exit code if nothing else fires. `format` and `watch` refuse likewise.
    // `analyze`, `explain`, `conformance` and the LSP keep degrading with a
    // warning: they dump or serve what oxabl found rather than gate on it.
    //
    // "Could not use" is broader than "malformed TOML": `StyleGuide` denies
    // unknown fields, so a syntactically valid file naming a key oxabl does not
    // know lands here too. An unknown lint rule or group name does not: it is a
    // `ConfigWarning::Lint`, and the rest of `[workspace.lint]` still applies.
    //
    // Every other warning stays a warning. A `.df` that would not load, or a
    // `--schema` directory that matched nothing (A2), leaves the rest of the
    // configuration intact, so the run still means what it says.
    if let Some(msg) = config_error(&warnings) {
        eprintln!("error: {msg}");
        return ExitCode::from(2);
    }
    let channels = match check_channels(config.features, no_format) {
        Ok(channels) => channels,
        Err(msg) => {
            eprintln!("error: {msg}");
            return ExitCode::from(2);
        }
    };
    // Recording findings of a channel that does not run would erase the entries
    // the baseline holds for these files.
    if !channels.diagnostics && baseline_file.is_some_and(|args| args.update) {
        eprintln!(
            "error: --update-baseline needs diagnostics, which [workspace.features] turns off \
             in oxabl.toml"
        );
        return ExitCode::from(2);
    }
    // The run after the fix phase says what the fix phase did, and not what the
    // run before it already said.
    if let Some(report) = &fixed {
        report.print();
    } else {
        for warning in &warnings {
            eprintln!("warning: {warning}");
        }
        note_disabled_features(config.features);
    }

    // Discovery through the shared walker: a named file is checked regardless of
    // extension, a directory is walked under the configured root extensions
    // (`[workspace.sources].root_extensions`). A missing path and an empty tree
    // are distinct facts but the same usage error (exit 2).
    let files = match discover_path_in_excluding(
        path,
        &config.root_extensions,
        config.exclude_root(path),
        &config.source_excludes,
    ) {
        Ok(files) => files,
        Err(e) => {
            eprintln!("error: {e}");
            return ExitCode::from(2);
        }
    };

    // A `.df` is not an ABL root: the walk may find one (a project that lists
    // `df` among its root extensions) and a person may name one, and neither is
    // parsed as ABL.
    let (files, named_df) = split_named_df(files);
    let df_targets = df_targets(path, named_df, &config);

    // The ratchet counts fixed findings, so a run that collects no lint
    // findings cannot apply it. `--ratchet` must not pass as if it had; the
    // `oxabl.toml` key leaves a run that turned lint off as it was.
    let lint_collected = channels.diagnostics && !no_lint;
    if !lint_collected && baseline_file.is_some_and(|args| args.ratchet) {
        eprintln!(
            "error: --ratchet needs diagnostics, which [workspace.features] turns off \
             (diagnostics = false)"
        );
        return ExitCode::from(2);
    }
    let ratchet =
        lint_collected && baseline_file.is_some_and(|args| args.ratchet || config.baseline.ratchet);
    let open = |args: BaselineArgs<'_>| baseline::Run::open(args.file, args.update, ratchet, path);
    let baseline = match baseline_file.map(open) {
        None => None,
        Some(Ok(run)) => Some(run),
        Some(Err(msg)) => {
            eprintln!("error: {msg}");
            return ExitCode::from(2);
        }
    };

    // Absolute spellings of the discovered files, for the index alone. The
    // display paths below stay exactly as the user typed them; these exist
    // because the index keys files by path, and a name lookup spells a candidate
    // by joining an *absolutized* include path — so a walk that handed over
    // `./src/a.cls` would look like a second, different file from the one a class
    // lookup finds, splitting one file into two identities.
    let indexed: Vec<PathBuf> = files
        .iter()
        .map(|f| std::path::absolute(f).unwrap_or_else(|_| f.clone()))
        .collect();

    // One cache for the run, so each include is read once however many roots
    // include it.
    let fs = CachedFileSystem::new(source_note::file_system(&config, path));
    // One run handle, so one cross-file index spans the whole walk: files sharing
    // a parent class read it once, not once each. The per-file handle below is a
    // pointer copy off this one.
    // The walk's own file list — no directory scan — scanned once, on `jobs`
    // threads, which is what lets a `DEFINE SHARED` consumer find its producer
    // even when no `RUN` names the producing file. The first file that asks for
    // a producer starts the scan and waits for all of it; the other files do
    // not wait, and a walk in which no file asks scans nothing.
    let producers = LintPipeline::new(&config, &fs).deferred_producers(&indexed, jobs);
    // Each thread has an index of its own, but a file that many roots reach is
    // indexed once for the run, by the first thread that reaches it.
    let facts = oxabl_pipeline::SharedFacts::default();
    // The fixes of a finding need what is known of each `&IF` branch; only
    // the JSON report and `--fix` use them.
    let track_branches = json_output || fixing.is_some();
    // The classes of the include paths, walked once and only when a finding
    // asks for them (a missing class check or a `USING` fix).
    let classes = oxabl_daemon::completion::WalkedCatalog::new(&fs)
        .with_excludes(config.config_root.clone(), config.source_excludes.clone());
    let lint = LintPipeline::new(&config, &fs)
        .with_preprocess(preprocess)
        .with_branch_tracking(track_branches)
        .with_deferred_producers(&producers)
        .with_shared_facts(&facts)
        .with_class_catalog(&classes);
    // The format pipeline is built from the resolved style and nothing else, so
    // it *cannot* see expanded macro text however this walk is configured (R4).
    let format = FormatPipeline::new(config.style.clone());

    // Include files in a walked directory. They count as ABL files here: a
    // directory of nothing else is checked, not a usage error.
    let fragments: Vec<(PathBuf, PathBuf)> = if channels.diagnostics && !no_lint && path.is_dir() {
        walk_include_fragments_excluding(path, config.exclude_root(path), &config.source_excludes)
            .into_iter()
            .map(|file| {
                let indexed_path = std::path::absolute(&file).unwrap_or_else(|_| file.clone());
                (file, indexed_path)
            })
            .filter(|(_, indexed_path)| lint.with_file(indexed_path).context_free_rules_enabled())
            .collect()
    } else {
        Vec::new()
    };
    // A directory of r-code alone has nothing to analyse and much to judge.
    let hygiene = (channels.diagnostics && !no_lint && fixing.is_none())
        .then(|| check_hygiene::wanted(path, &config))
        .flatten();
    if files.is_empty() && fragments.is_empty() && df_targets.is_empty() && hygiene.is_none() {
        eprintln!("error: no ABL files found in {}", path.display());
        return ExitCode::from(2);
    }

    // Judging needs the roots of the whole workspace: the walk starts at the
    // directory of `oxabl.toml` and every include path lies below it. Only a
    // fragment that text-wise creates something can report HD005.
    let workspace = std::path::absolute(path)
        .ok()
        .filter(|abs| oxabl_workspace::find_workspace_root(abs).as_deref() == Some(abs.as_path()))
        .filter(|abs| {
            let up = |p: &PathBuf| p.components().any(|c| c == std::path::Component::ParentDir);
            config
                .include_paths
                .iter()
                .all(|p| p.starts_with(abs) && !up(p))
                // Resolved against each root's directory: an absolute path must
                // lie below the workspace, a relative one must not climb out.
                && config
                    .root_relative_include_paths
                    .iter()
                    .all(|p| if p.is_absolute() { p.starts_with(abs) } else { true } && !up(p))
        });
    let judged: Vec<PathBuf> = if workspace.is_some() {
        fragments
            .iter()
            .filter(|(file, key)| {
                lint.with_file(key).rule_enabled(oxabl_lint::HD005)
                    && read_source(file, config.decoding)
                        .is_ok_and(|text| text.to_ascii_lowercase().contains("create"))
            })
            .map(|(_, key)| key.clone())
            .collect()
    } else {
        Vec::new()
    };
    let skip: Vec<PathBuf> = baseline_file
        .into_iter()
        .filter_map(|args| std::path::absolute(args.file).ok())
        .collect();
    let pools =
        oxabl_pipeline::IncluderPools::new(&indexed, &judged, jobs, workspace, &skip, || {
            LintPipeline::new(&config, &fs)
                .with_preprocess(preprocess)
                .with_deferred_producers(&producers)
                .with_shared_facts(&facts)
                .with_class_catalog(&classes)
        });
    pools.prepare();
    let judge = |include: &Path, result: oxabl_pipeline::LintResult| pools.judge(include, result);
    let pass = CheckPass {
        json_output,
        fingerprints: output == CheckFormat::Sarif,
        summary: summary.is_some(),
        diagnostics: channels.diagnostics,
        no_lint,
        no_format: !channels.format,
        include_findings,
        pools: Some(&judge),
        fail_on_encrypted,
        baseline: baseline.as_ref(),
        format: &format,
        reader: fs.inner(),
        collect_includers: preprocess && !fragments.is_empty(),
        includers: std::sync::OnceLock::new(),
        keep_sources: fixing.is_some(),
    };
    // Files first, then include fragments, so the output order is the serial
    // order whatever the thread count. The fragments run as a second batch:
    // they need the roots' include lists.
    let root_tasks: Vec<Task<'_>> = files
        .iter()
        .zip(&indexed)
        .map(|(file, indexed_path)| Task {
            file,
            indexed_path,
            fragment: false,
        })
        .collect();
    let fragment_tasks: Vec<Task<'_>> = fragments
        .iter()
        .map(|(file, indexed_path)| Task {
            file,
            indexed_path,
            fragment: true,
        })
        .collect();

    // TX004 asks for the summaries of its callees. Built once over the walk and
    // shared, as each thread's handle would otherwise build its own.
    let summaries = (channels.diagnostics && !no_lint && lint.callee_summaries_enabled())
        .then(|| std::sync::Arc::new(lint.build_run_effect_summaries(&indexed, jobs)));
    let lint = match &summaries {
        Some(s) => lint.with_effect_summaries(std::sync::Arc::clone(s)),
        None => lint,
    };

    let mut totals = Totals {
        silent: fixing.is_some(),
        includers: pass.collect_includers.then(|| {
            IncludersBuilder::new(
                fragments
                    .iter()
                    .map(|(_, indexed_path)| indexed_path.as_path()),
                files.len(),
            )
        }),
        ..Totals::default()
    };
    // One for all workers: each has a pipeline of its own.
    let include_runs = oxabl_pipeline::IncludeRuns::default();
    for (tasks, last) in [(&root_tasks, false), (&fragment_tasks, true)] {
        if last && let Some(builder) = totals.includers.take() {
            let _ = pass.includers.set(builder.finish());
        }
        run_ordered(
            jobs.min(tasks.len()),
            config.decoding,
            &lint,
            || {
                let handle = LintPipeline::new(&config, &fs)
                    .with_preprocess(preprocess)
                    .with_branch_tracking(track_branches)
                    .with_deferred_producers(&producers)
                    .with_shared_facts(&facts)
                    .with_class_catalog(&classes)
                    .with_include_runs(&include_runs);
                match &summaries {
                    Some(s) => handle.with_effect_summaries(std::sync::Arc::clone(s)),
                    None => handle,
                }
            },
            tasks,
            |lint, texts, task| pass.run(lint, texts, task),
            |unit| totals.absorb(unit),
        );
    }
    // The `.df` files come after the ABL files, so the output keeps one order
    // at any thread count. The fix phase has no fix for them and skips them.
    if fixing.is_none() && channels.diagnostics && !no_lint {
        for unit in df_units(&pass, &config, &fs, &df_targets) {
            totals.absorb(unit);
        }
    }
    if let Some(ask) = hygiene {
        for unit in check_hygiene::units(&pass, path, &config, ask) {
            totals.absorb(unit);
        }
    }
    let included_roots = included_roots(&totals);
    drop_fixes_of(&mut totals, &included_roots);
    if let Some(mode) = fixing {
        // The fix phase wrote what it could. The run starts again over the
        // files as they are on disk, so its findings, its format channel and its
        // exit code describe what a person finds after the fixes.
        let applied = check_fix::apply(&mode, &totals, &lint, config.decoding);
        return run_check(
            path,
            output,
            preprocess,
            include_paths,
            schema_path,
            no_lint,
            no_format,
            baseline_file,
            include_findings,
            fail_on_encrypted,
            summary,
            jobs,
            FixPhase::Fixed(applied),
        );
    }
    if let Some(report) = &mut fixed {
        totals.failures.append(&mut report.failures);
    }
    let Totals {
        diagnostics,
        preproc,
        mut failures,
        drifted,
        unjudged,
        fragment_roots,
        include_diagnostics,
        include_files_checked,
        encrypted_files,
        withheld_files,
        df_files_checked,
        includers: _,
        row_files: _,
        included: _,
        unread: _,
        silent: _,
        fix_sources: _,
    } = totals;
    let not_checked = encrypted_files + withheld_files;

    let baseline = match baseline.map(|run| run.finish(channels.diagnostics && !no_lint)) {
        None => None,
        Some(Ok(report)) => {
            surface_baseline(&report);
            Some(report)
        }
        Some(Err(msg)) => {
            eprintln!("error: {msg}");
            failures.push(CheckJsonFailure {
                path: baseline_file
                    .map_or_else(String::new, |args| args.file.display().to_string()),
                reason: msg,
            });
            None
        }
    };

    let summary = summary.map(|top| {
        let mut summary = summarize(&diagnostics, &include_diagnostics, top);
        summary.baselined = baseline
            .as_ref()
            .map(|report| CheckJsonBaselined::new(&report.recorded, top));
        summary
    });
    let stale = baseline.as_ref().map_or(0, |r| r.stale_entries.len());

    if json_output {
        let report = CheckJsonReport {
            // 2: `preproc_diagnostics` became `preproc`, matching `analyze`'s
            // envelope, and its rows gained a `path` (D1).
            // 3: a diagnostic row carries its `help` line when it has one.
            // 4: a diagnostic row carries its `related` locations.
            // 5: a finding in an include carries its `includers`, and `summary`
            // is there with `--summary`.
            // 6: a diagnostic row carries its quick `fixes`, and `--fix` adds
            // the `fix` object.
            // 7: `--ratchet` adds `baseline.ratchet` and
            // `baseline.stale_entries`, and `summary` with `--baseline` has
            // `baselined`.
            version: 7,
            files_checked: files.len() - not_checked + df_files_checked,
            include_files_checked,
            encrypted_files,
            withheld_files,
            lint_enabled: channels.diagnostics && !no_lint,
            diagnostics,
            format_enabled: channels.format,
            format: CheckJsonFormat {
                drifted_count: drifted.len(),
                drifted,
            },
            preproc,
            unjudged_symbols: unjudged,
            fragment_roots,
            include_diagnostics,
            failures,
            baseline,
            summary,
            fix: fixed.as_ref().map(check_fix::Report::json),
        };
        let printed = match output {
            CheckFormat::Github => {
                let root = ci_output::root_of(path);
                print!("{}", ci_output::github(&report, &root, config.decoding));
                Ok(())
            }
            CheckFormat::Sarif => {
                let root = ci_output::root_of(path);
                let warnings: Vec<String> = warnings.iter().map(ToString::to_string).collect();
                let log = ci_output::sarif(&report, &root, config.decoding, &warnings);
                serde_json::to_string_pretty(&log).map(|s| println!("{s}"))
            }
            CheckFormat::Json | CheckFormat::Text => {
                serde_json::to_string_pretty(&report).map(|s| println!("{s}"))
            }
        };
        if let Err(e) = printed {
            eprintln!("error: json serialize: {e}");
            return ExitCode::from(6);
        }
        // The report owns every count now, so recompute the exit from it.
        return check_exit_code(
            report.diagnostics.len() + report.include_diagnostics.len(),
            report.format.drifted_count,
            report.failures.len() + stale,
        );
    }

    if let Some(summary) = &summary {
        print!("{}", render_summary(summary));
    }

    if let Some(report) = &baseline {
        print!("{}", render_stale(report));
    }

    // The drift channel: the paths first, the count as a trailing total (R14),
    // pointing at the command that fixes them.
    if !drifted.is_empty() {
        println!();
        println!("Files that would be reformatted:");
        for file in &drifted {
            println!("  {file}");
        }
        let plural = if drifted.len() == 1 { "file" } else { "files" };
        println!(
            "{} {plural} would be reformatted — run `oxabl format {}` to fix.",
            drifted.len(),
            project::command_argument(path)
        );
    }

    // A passing run says what it checked (D5). Silence on success reads the same
    // as silence on a mistyped path that happened to resolve to one clean file,
    // and a green light that might mean "I checked nothing you cared about" is not
    // one CI can trust. Printed only when the gate actually passed, so it is
    // unambiguously the pass message rather than a header over a list of problems.
    //
    // Text mode only: `--json` already carries `files_checked`, and a prose line
    // beside the document would make stdout unparseable.
    if diagnostics.is_empty()
        && include_diagnostics.is_empty()
        && drifted.is_empty()
        && failures.is_empty()
        && stale == 0
    {
        let checked = files.len() - not_checked + df_files_checked;
        let plural = if checked == 1 { "file" } else { "files" };
        let includes = match include_files_checked {
            0 => String::new(),
            1 => " and 1 include file".to_string(),
            n => format!(" and {n} include files"),
        };
        let encrypted = match encrypted_files {
            0 => String::new(),
            n => format!(" ({n} encrypted, not checked)"),
        };
        let withheld = match withheld_files {
            0 => String::new(),
            n => format!(" ({n} reaching encrypted source, not checked)"),
        };
        let lint_channel = if !channels.diagnostics {
            "diagnostics off"
        } else if no_lint {
            "lint suppressed"
        } else {
            "no findings"
        };
        let format_channel = if !config.features.format {
            "format off"
        } else if no_format {
            "format suppressed"
        } else {
            "no drift"
        };
        println!(
            "checked {checked} {plural}{includes}{encrypted}{withheld}: {lint_channel}, {format_channel}"
        );
    }

    check_exit_code(
        diagnostics.len() + include_diagnostics.len(),
        drifted.len(),
        failures.len() + stale,
    )
}

/// What `check` prints on stdout.
#[derive(Debug, Clone, Copy, PartialEq, Eq, clap::ValueEnum)]
enum CheckFormat {
    /// The findings as text.
    Text,
    /// The report of `--json`.
    Json,
    /// A SARIF 2.1.0 log.
    Sarif,
    /// GitHub Actions annotations.
    Github,
}

/// What `check` was told about its baseline file.
#[derive(Clone, Copy)]
struct BaselineArgs<'a> {
    file: &'a Path,
    update: bool,
    /// `--ratchet`; `[workspace.baseline]` can turn it on too.
    ratchet: bool,
}

/// The entries that fail a ratcheted run, each named so that a person can find
/// it in the file. Empty without the ratchet.
fn render_stale(report: &baseline::Report) -> String {
    let count = report.stale_entries.len();
    if count == 0 {
        return String::new();
    }
    let mut out = format!(
        "\nStale baseline entries (fixed, but still in {}):\n",
        report.path
    );
    for entry in &report.stale_entries {
        let reason = entry
            .reason
            .as_ref()
            .map_or_else(String::new, |reason| format!(" (reason: {reason})"));
        out.push_str(&format!(
            "  {}: {} {} [hash {}]{reason}\n",
            entry.path, entry.code, entry.message, entry.hash
        ));
    }
    let plural = if count == 1 { "entry" } else { "entries" };
    out.push_str(&format!(
        "{count} stale {plural} — run `oxabl check` with --update-baseline to remove them.\n"
    ));
    out
}

/// The baseline counts, on stderr: they qualify the run like the coverage notes
/// do, so `--json` stdout stays one document.
fn surface_baseline(report: &baseline::Report) {
    let stale = report.stale.unwrap_or(0);
    if report.updated {
        eprintln!(
            "baseline: updated {} ({} added, {stale} removed)",
            report.path, report.new
        );
        if report.outside_root > 0 {
            eprintln!("{}", outside_root_note(report));
        }
        return;
    }
    let stale_note = match report.stale {
        None => "stale not counted under --no-lint".to_string(),
        Some(0) => "0 stale".to_string(),
        Some(n) if report.ratchet => format!("{n} stale (fixed; the ratchet fails the run)"),
        Some(n) => format!("{n} stale (fixed; run with --update-baseline to remove them)"),
    };
    eprintln!(
        "baseline: {} new, {} baselined, {stale_note}",
        report.new, report.baselined
    );
    if report.outside_root > 0 {
        eprintln!("{}", outside_root_note(report));
    }
}

/// The note for findings in files outside the baseline root.
fn outside_root_note(report: &baseline::Report) -> String {
    format!(
        "baseline: {} finding(s) in files outside the baseline root were reported, not recorded",
        report.outside_root
    )
}

/// The file name of an include reference as written, in lower case.
fn include_file_name(name: &str) -> String {
    name.rsplit(['/', '\\'])
        .next()
        .unwrap_or(name)
        .trim()
        .to_ascii_lowercase()
}

/// The files that have rows with fixes and that another root of the run
/// includes, or may include: a root reads the file, or names an include of
/// the same file name that it did not read. The paths are compared in their
/// canonical spelling and given as `row_files` spells them.
fn included_roots(totals: &Totals) -> HashSet<PathBuf> {
    let canonical = |path: &Path| {
        oxabl_common::test_tally::within(
            || "check".to_string(),
            || oxabl_common::test_tally::count(oxabl_common::test_tally::INCLUDED_ROOT_RESOLVED),
        );
        canonical_or_self(path)
    };
    let mut rows = totals.diagnostics.iter();
    let with_fixes: Vec<(&Path, PathBuf)> = totals
        .row_files
        .iter()
        .filter_map(|(file, count)| {
            // `fold` takes every row of the file; `any` would leave the rest to the next one.
            let has_fixes = rows
                .by_ref()
                .take(*count)
                .fold(false, |found, row| found | !row.fixes.is_empty());
            let file = file.as_deref().filter(|_| has_fixes)?;
            Some((file, canonical(file)))
        })
        .collect();
    if with_fixes.is_empty() {
        return HashSet::new();
    }
    let included: HashSet<PathBuf> = totals.included.iter().map(|p| canonical(p)).collect();
    let named = |file: &Path| {
        file.file_name().is_some_and(|name| {
            totals
                .unread
                .contains(&name.to_string_lossy().to_ascii_lowercase())
        })
    };
    with_fixes
        .into_iter()
        .filter(|(_, real)| included.contains(real) || named(real))
        .map(|(file, _)| file.to_path_buf())
        .collect()
}

/// Drop the fixes of the rows of each file in `files`: an edit there changes
/// the root that includes it too.
fn drop_fixes_of(totals: &mut Totals, files: &HashSet<PathBuf>) {
    if files.is_empty() {
        return;
    }
    let mut rows = totals.diagnostics.iter_mut();
    for (file, count) in &totals.row_files {
        let drop = file.as_ref().is_some_and(|f| files.contains(f));
        for row in rows.by_ref().take(*count) {
            if drop {
                row.fixes.clear();
            }
        }
    }
}

/// `check`'s exit code (R15): `1` when either channel produced something or a
/// file failed, `0` otherwise.
///
/// The coverage note is deliberately *not* an input here (R26): "this file was
/// partly unjudgeable" is not "this file has a problem", and a gate that failed
/// on it would punish the honesty signal.
fn check_exit_code(findings: usize, drifted: usize, failures: usize) -> ExitCode {
    if findings > 0 || drifted > 0 || failures > 0 {
        ExitCode::from(1)
    } else {
        ExitCode::SUCCESS
    }
}

fn is_zero(n: &usize) -> bool {
    *n == 0
}

/// What one unit of `check` work printed, in order, per stream.
///
/// A worker cannot print: another worker's lines would land between its own. It
/// records instead, and the run replays each unit in file order, so stdout and
/// stderr read the same at any thread count.
#[derive(Default)]
struct Output(Vec<(Stream, String)>);

#[derive(Clone, Copy, PartialEq)]
enum Stream {
    Out,
    Err,
}

impl Output {
    fn out(&mut self, text: String) {
        self.push(Stream::Out, text);
    }

    fn err(&mut self, text: String) {
        self.push(Stream::Err, text);
    }

    fn push(&mut self, stream: Stream, text: String) {
        if text.is_empty() {
            return;
        }
        match self.0.last_mut() {
            Some((last, buffer)) if *last == stream => buffer.push_str(&text),
            _ => self.0.push((stream, text)),
        }
    }

    fn flush(self) {
        for (stream, text) in self.0 {
            match stream {
                Stream::Out => print!("{text}"),
                Stream::Err => eprint!("{text}"),
            }
        }
    }
}

/// One file's contribution to the run: what it printed and what it adds to the
/// report.
#[derive(Default)]
struct Unit {
    output: Output,
    diagnostics: Vec<CheckJsonDiagnostic>,
    preproc: Vec<CheckJsonDiagnostic>,
    failures: Vec<CheckJsonFailure>,
    include_diagnostics: Vec<CheckJsonIncludeFinding>,
    drifted: Option<String>,
    unjudged: usize,
    fragment_root: Option<String>,
    include_file_checked: bool,
    encrypted: bool,
    /// The unit is a `.df` file that the lint read.
    df_checked: bool,
    /// The unit reaches encrypted source, so its findings are withheld.
    withheld: bool,
    /// The root's display path and, for each include it read, the include's
    /// path and the line of the root's `{...}` site. Only when the run looks
    /// for includers.
    includes: Option<(String, Vec<(PathBuf, usize)>)>,
    /// The file the rows of `diagnostics` belong to, and every file its
    /// expansion read. A file that another root reads gets no fixes.
    file: Option<PathBuf>,
    reads: Vec<PathBuf>,
    /// The names of the includes the root's expansion did not read.
    unread: Vec<String>,
    /// The text of the root, when the run keeps it for `--fix` and the root
    /// has findings with fixes.
    fix_source: Option<String>,
}

/// The run's report, built from its units in file order.
#[derive(Default)]
struct Totals {
    diagnostics: Vec<CheckJsonDiagnostic>,
    preproc: Vec<CheckJsonDiagnostic>,
    failures: Vec<CheckJsonFailure>,
    drifted: Vec<String>,
    unjudged: usize,
    fragment_roots: Vec<String>,
    include_diagnostics: Vec<CheckJsonIncludeFinding>,
    include_files_checked: usize,
    encrypted_files: usize,
    withheld_files: usize,
    /// The `.df` files that the lint read.
    df_files_checked: usize,
    includers: Option<IncludersBuilder>,
    /// The file of each run of rows of `diagnostics`, with the number of rows.
    row_files: Vec<(Option<PathBuf>, usize)>,
    /// Every file that a root of the run read through an include, once each:
    /// most roots of a workspace read the same ones.
    included: HashSet<PathBuf>,
    /// The file names of the includes that a root of the run did not read, in
    /// lower case.
    unread: HashSet<String>,
    /// The fix phase prints nothing: the analysis after it does.
    silent: bool,
    /// The text that a root with fixes was analysed from, by file.
    fix_sources: HashMap<PathBuf, String>,
}

impl Totals {
    fn absorb(&mut self, unit: Unit) {
        if !self.silent {
            unit.output.flush();
        }
        if let (Some(file), Some(text)) = (&unit.file, unit.fix_source) {
            self.fix_sources.insert(file.clone(), text);
        }
        self.row_files.push((unit.file, unit.diagnostics.len()));
        self.included.extend(unit.reads);
        self.unread
            .extend(unit.unread.iter().map(|name| include_file_name(name)));
        if let (Some(builder), Some((root, includes))) = (&mut self.includers, unit.includes) {
            builder.add(&root, includes);
        }
        self.diagnostics.extend(unit.diagnostics);
        self.preproc.extend(unit.preproc);
        self.failures.extend(unit.failures);
        self.drifted.extend(unit.drifted);
        self.unjudged += unit.unjudged;
        self.fragment_roots.extend(unit.fragment_root);
        self.include_diagnostics.extend(unit.include_diagnostics);
        self.include_files_checked += usize::from(unit.include_file_checked);
        self.encrypted_files += usize::from(unit.encrypted);
        self.withheld_files += usize::from(unit.withheld);
        self.df_files_checked += usize::from(unit.df_checked);
    }
}

/// One file `check` analyses: a root of the walk, or an include fragment that
/// only the context-free rules read.
struct Task<'a> {
    file: &'a Path,
    indexed_path: &'a Path,
    fragment: bool,
}

/// Judges the lint result of an include fragment by the roots of the walk.
type Judge<'a> =
    dyn Fn(&Path, oxabl_pipeline::LintResult) -> oxabl_pipeline::LintResult + Sync + 'a;

/// The settings of one `check` run, read by every worker.
struct CheckPass<'a> {
    json_output: bool,
    /// `--summary`: the findings are counted, not printed.
    summary: bool,
    /// Whether the diagnostics channel runs at all (`[workspace.features]`).
    diagnostics: bool,
    no_lint: bool,
    no_format: bool,
    include_findings: bool,
    /// What the roots of the walk say about the widget pools of its include
    /// fragments. `None` leaves each fragment judged alone.
    pools: Option<&'a Judge<'a>>,
    fail_on_encrypted: bool,
    baseline: Option<&'a baseline::Run>,
    format: &'a FormatPipeline,
    /// Reads the files of the walk, decoded as configured.
    reader: &'a EncodedFileSystem,
    /// Whether the roots note their includes, because an include file is
    /// checked too.
    collect_includers: bool,
    /// Set once every root has run; the include files read it.
    includers: std::sync::OnceLock<Includers>,
    /// Whether a root keeps its text when its findings have fixes (`--fix`).
    keep_sources: bool,
    /// Whether each row gets a fingerprint, for `--format sarif`.
    fingerprints: bool,
}

impl CheckPass<'_> {
    /// Whether the findings stay off stdout: `--json` and `--summary` print a
    /// document of their own.
    fn quiet(&self) -> bool {
        self.json_output || self.summary
    }

    fn run(&self, lint: &LintPipeline<'_>, texts: &mut IncludeFiles, task: &Task<'_>) -> Unit {
        if task.fragment {
            self.fragment(lint, task.file, task.indexed_path)
        } else {
            self.root(lint, texts, task.file, task.indexed_path)
        }
    }

    fn root(
        &self,
        lint: &LintPipeline<'_>,
        texts: &mut IncludeFiles,
        file: &Path,
        indexed_path: &Path,
    ) -> Unit {
        let mut unit = Unit::default();
        let display = file.display().to_string();
        let stored = match self.reader.read_file(file) {
            Ok(stored) => stored,
            Err(e) if oxabl_workspace::is_encrypted(&e) => {
                self.report_encrypted(file, &mut unit, true);
                return unit;
            }
            Err(e) => {
                // Report and continue (R24): one unreadable file must not cost
                // the caller every other file's findings.
                unit.output
                    .err(format!("error: cannot read {display}: {e}\n"));
                unit.failures.push(CheckJsonFailure {
                    path: display,
                    reason: format!("cannot read: {e}"),
                });
                return unit;
            }
        };

        let source = &stored.text;

        // The analysis makes the raw unit when the root expands to itself, and
        // the format check then reads it: the root is lexed and parsed once.
        // Any other root makes no unit; the analysis lexes and parses its
        // expansion and the format check its text, as ever. The unit lives to
        // the end of this root.
        let raw = oxabl_pipeline::LazyRawUnit::new(source);

        if self.diagnostics {
            self.diagnose(lint, texts, file, indexed_path, &raw, &mut unit);
        }

        if !self.no_format {
            // The same `FormatPipeline` `oxabl format` drives, so `check`'s
            // drift answer and `format --check`'s cannot disagree (KTD7). With
            // no unit (the root does not expand to itself, the analysis is
            // off, or the lexer or the parser panicked) the text goes through
            // `format`, whose own guard reports a panic. A unit that the
            // analysis could not make reports its panic here too.
            let outcome = self.format.format_lazy(&raw);
            let unwritable = outcome
                .output()
                .and_then(|formatted| stored.encode(formatted).err());
            if let Some(e) = unwritable {
                // `oxabl format` would refuse to write this file, so "run
                // `oxabl format`" is no fix: report the file as a failure.
                unit.output
                    .err(format!("error: cannot write {display}: {e}\n"));
                unit.failures.push(CheckJsonFailure {
                    path: display,
                    reason: format!("cannot write: {e}"),
                });
            } else if outcome.changed() {
                unit.drifted = Some(display);
            } else if let Some(not_formatted) = outcome.not_formatted() {
                if not_formatted.is_internal_panic() {
                    // An oxabl bug, not a property of the input (R5): worth a
                    // failure entry and exit 1.
                    unit.output.err(format!(
                        "error: formatting failed on {display}: {}\n",
                        not_formatted.reason()
                    ));
                    unit.failures.push(CheckJsonFailure {
                        path: display,
                        reason: not_formatted.reason(),
                    });
                } else {
                    // A deliberate bail is expected behavior on some inputs and
                    // is *not* drift, so it stays neutral — the same call
                    // `format --check` makes.
                    unit.output
                        .err(format!("{display}: {}\n", not_formatted.reason()));
                }
            }
        }
        unit
    }

    /// An encrypted file: its one `SOURCE001` warning, in the channel of the
    /// preprocessor warnings. No other finding is reported and the file is not
    /// format-checked. The bytes were detected by the read, so nothing is read
    /// or detected again. The warning does not depend on `--no-preprocess`: the
    /// file is skipped either way. Only a `root` is counted, and only a root
    /// fails the run under `--fail-on-encrypted`; an include file of a walk is
    /// only warned about.
    fn report_encrypted(&self, file: &Path, unit: &mut Unit, root: bool) {
        unit.encrypted = root;
        let display = file.display().to_string();
        if root && self.fail_on_encrypted {
            unit.output.err(format!(
                "error: {display}: encrypted, not checked (--fail-on-encrypted)\n"
            ));
            unit.failures.push(CheckJsonFailure {
                path: display.clone(),
                reason: "encrypted, not checked".to_string(),
            });
        }
        let encrypted = oxabl_pipeline::encrypted_root_diagnostics();
        // The warning has no position in the text, so no text is shown.
        surface_collected_preproc(file, &Lines::new(""), &encrypted, &mut unit.output);
        if self.json_output {
            let map = SourceMap::new("");
            unit.preproc.extend(
                encrypted
                    .by_source(oxabl_analyze::DiagnosticSource::Preproc)
                    .map(|c| check_json_diagnostic(&display, &map, c, None)),
            );
        }
    }

    /// A unit that reaches encrypted source: its findings are withheld and the
    /// note is already reported. Only a `root` is counted, and only a root
    /// fails the run under `--fail-on-encrypted`.
    fn withhold(&self, display: &str, unit: &mut Unit, root: bool) {
        unit.withheld = root;
        if root && self.fail_on_encrypted {
            unit.output.err(format!(
                "error: {display}: reaches encrypted source, not checked (--fail-on-encrypted)\n"
            ));
            unit.failures.push(CheckJsonFailure {
                path: display.to_string(),
                reason: "reaches encrypted source, not checked".to_string(),
            });
        }
    }

    /// The diagnostics channel of one root: its parse, preprocessor, semantic and
    /// lint findings.
    fn diagnose(
        &self,
        lint: &LintPipeline<'_>,
        texts: &mut IncludeFiles,
        file: &Path,
        indexed_path: &Path,
        raw: &oxabl_pipeline::LazyRawUnit<'_>,
        unit: &mut Unit,
    ) {
        let display = file.display().to_string();
        let source = raw.text();
        // The pipeline runs whatever `--no-lint` says (A1): it is the only source
        // of parse and semantic diagnostics too, and those gate regardless.
        //
        // Identity, so this file is excluded from its own cross-file lookups:
        // the bytes just read are what is being analysed, and resolving a name
        // to the same file on disk would attribute it to itself as a foreign
        // dependency.
        let (result, origins) = if self.collect_includers {
            lint.with_file(indexed_path).run_with_unit(raw)
        } else {
            (lint.with_file(indexed_path).run_with_unit(raw).0, None)
        };
        let root = Lines::new(source);
        unit.file = Some(indexed_path.to_path_buf());
        unit.reads = result.dependency_paths().to_vec();
        unit.unread = result.unread_includes().to_vec();
        if let Some(origins) = origins {
            let map = root.map();
            let lines = origins
                .into_iter()
                .map(|origin| (origin.path, map.lookup(origin.site.start as usize).0))
                .collect();
            unit.includes = Some((display.clone(), lines));
        }
        if let Some(panic) = result.failure() {
            unit.output
                .err(format!("error: analysis failed on {display}: {panic}\n"));
            unit.failures.push(CheckJsonFailure {
                path: display.clone(),
                reason: panic.to_string(),
            });
        } else {
            // Preprocessor diagnostics keep their own channel — surfaced by the
            // same helper `analyze` uses, so the two cannot drift. They are
            // coverage warnings, not findings, and never move the exit code: an
            // elided include still parses.
            surface_collected_preproc(file, &root, result.diagnostics(), &mut unit.output);
            let withheld = reaches_encrypted(&result);
            // Machine-readable, through the *same* row builder the findings use
            // (D1): an entry names its file, so two files losing coverage on
            // different includes are two distinguishable entries.
            //
            // Only `--json` reads these rows, and most files have no preproc
            // diagnostic at all — so the `SourceMap` (a scan of the whole file) is
            // built behind both conditions, the way the findings rows below build
            // theirs only once there is a finding.
            if self.json_output {
                let mut collected = result
                    .by_source(oxabl_analyze::DiagnosticSource::Preproc)
                    .peekable();
                if collected.peek().is_some() {
                    let map = root.map();
                    unit.preproc
                        .extend(collected.map(|c| check_json_diagnostic(&display, map, c, None)));
                }
            }

            // Nothing was judged: the baseline must not see the file, or its
            // entries would read as fixed.
            if withheld {
                self.withhold(&display, unit, true);
                return;
            }

            // `--no-lint` is a **filter on the reported set**, exactly as it is
            // for `analyze`: the lint-sourced entries go, the parse and semantic
            // ones stay. Two chained calls to the one shared filter rather than a
            // second hand-rolled predicate.
            let reported = result.excluding_source(oxabl_analyze::DiagnosticSource::Preproc);
            let reported = if self.no_lint {
                reported.excluding_source(oxabl_analyze::DiagnosticSource::Lint)
            } else {
                reported
            };
            report_findings(self, &display, indexed_path, &root, reported, None, unit);
            if self.keep_sources && unit.diagnostics.iter().any(|row| !row.fixes.is_empty()) {
                unit.fix_source = Some(source.to_string());
            }

            if self.include_findings {
                let no_lint = self.no_lint;
                let shown = result
                    .include_origin()
                    .iter()
                    .filter(|d| !no_lint || d.source != oxabl_analyze::DiagnosticSource::Lint);
                oxabl_common::test_tally::within(
                    || display.clone(),
                    || {
                        report_include_findings(
                            &display,
                            &root,
                            shown,
                            &result.diagnostics().label_files,
                            texts,
                            self.quiet(),
                            unit,
                        )
                    },
                );
            }

            // The unjudged-symbol note is a statement about the *count-gated lint
            // rules'* coverage, so it has nothing to qualify when those findings
            // are suppressed.
            if !self.no_lint
                && let Some(sem) = result.semantic()
            {
                if surface_source_context(sem, &mut unit.output) {
                    unit.fragment_root = Some(display.clone());
                } else {
                    unit.unjudged += surface_unjudged_symbols(sem, &mut unit.output);
                }
            }
        }
    }

    /// An include file in a walked directory: only the context-free rules
    /// report there, once, in the file itself. A root's own run drops findings
    /// that come from an include, so nothing is reported twice. Nothing else
    /// about an include is checked: it often does not parse or resolve without
    /// its includer.
    fn fragment(&self, lint: &LintPipeline<'_>, file: &Path, indexed_path: &Path) -> Unit {
        let mut unit = Unit::default();
        let display = file.display().to_string();
        let source = match self.reader.read_file(file).map(|stored| stored.text) {
            Ok(s) => s,
            Err(e) if oxabl_workspace::is_encrypted(&e) => {
                self.report_encrypted(file, &mut unit, false);
                return unit;
            }
            Err(e) => {
                unit.output
                    .err(format!("error: cannot read {display}: {e}\n"));
                unit.failures.push(CheckJsonFailure {
                    path: display,
                    reason: format!("cannot read: {e}"),
                });
                return unit;
            }
        };
        let result = lint.with_file(indexed_path).run_context_free(&source);
        let result = match self.pools {
            Some(judge) => judge(indexed_path, result),
            None => result,
        };
        if let Some(panic) = result.failure() {
            unit.output
                .err(format!("error: analysis failed on {display}: {panic}\n"));
            unit.failures.push(CheckJsonFailure {
                path: display,
                reason: panic.to_string(),
            });
            return unit;
        }
        let lines = Lines::new(source.as_str());
        if reaches_encrypted(&result) {
            surface_collected_preproc(file, &lines, result.diagnostics(), &mut unit.output);
            if self.json_output {
                unit.preproc.extend(
                    result
                        .by_source(oxabl_analyze::DiagnosticSource::Preproc)
                        .map(|c| check_json_diagnostic(&display, lines.map(), c, None)),
                );
            }
            self.withhold(&display, &mut unit, false);
            return unit;
        }
        unit.include_file_checked = true;
        let includers = self.includers.get().map(|found| found.of(indexed_path));
        report_findings(
            self,
            &display,
            indexed_path,
            &lines,
            result.into_diagnostics(),
            includers.as_ref(),
            &mut unit,
        );
        unit
    }
}

/// Whether the unit reached encrypted source, so its findings were withheld.
fn reaches_encrypted(result: &oxabl_pipeline::LintResult) -> bool {
    result
        .by_source(oxabl_analyze::DiagnosticSource::Preproc)
        .any(|c| c.diagnostic.code.0 == oxabl_workspace::ENCRYPTED_CODE)
}

/// Run `work` over `tasks` on `jobs` threads and hand every unit to `absorb`
/// in task order.
///
/// Each worker analyses through an index of its own, built by `own_lint`, and
/// keeps its own cache of include texts. One index shared by every worker
/// serialises them on its lock: at 24 threads it ran 2.4x slower. `jobs <= 1`
/// runs on the calling thread through `run_lint` with no thread at all.
fn run_ordered<'a>(
    jobs: usize,
    decoding: SourceDecoding,
    run_lint: &LintPipeline<'a>,
    own_lint: impl Fn() -> LintPipeline<'a> + Sync,
    tasks: &[Task<'_>],
    work: impl Fn(&LintPipeline<'_>, &mut IncludeFiles, &Task<'_>) -> Unit + Sync,
    absorb: impl FnMut(Unit),
) {
    // The calling thread's pipeline is not `Sync`, so it travels in the serial
    // state rather than in `work`.
    in_task_order(
        jobs,
        tasks,
        (Err(run_lint), IncludeFiles::new(decoding)),
        || (Ok(own_lint()), IncludeFiles::new(decoding)),
        |(lint, texts), task| {
            let lint = match lint {
                Ok(own) => &*own,
                Err(run) => *run,
            };
            work(lint, texts, task)
        },
        absorb,
    );
}

/// Run `work` over `tasks` on `jobs` threads and hand every result to
/// `absorb`, on the calling thread, in task order.
///
/// Each thread works on a state of its own from `thread_state`. `jobs <= 1`
/// runs on the calling thread with `serial_state` and no thread at all.
fn in_task_order<'t, T: Sync, S, R: Send>(
    jobs: usize,
    tasks: &'t [T],
    mut serial_state: S,
    thread_state: impl Fn() -> S + Sync,
    work: impl Fn(&mut S, &'t T) -> R + Sync,
    mut absorb: impl FnMut(R),
) {
    if jobs <= 1 {
        for task in tasks {
            absorb(work(&mut serial_state, task));
        }
        return;
    }
    let next = AtomicUsize::new(0);
    let (sender, receiver) = std::sync::mpsc::channel::<(usize, R)>();
    std::thread::scope(|scope| {
        for _ in 0..jobs {
            let sender = sender.clone();
            let (next, thread_state, work) = (&next, &thread_state, &work);
            oxabl_common::stack::builder()
                .spawn_scoped(scope, move || {
                    let mut state = thread_state();
                    loop {
                        let i = next.fetch_add(1, Ordering::Relaxed);
                        let Some(task) = tasks.get(i) else { break };
                        let result = work(&mut state, task);
                        if sender.send((i, result)).is_err() {
                            break;
                        }
                    }
                })
                .expect("failed to spawn a worker thread");
        }
        drop(sender);
        let mut waiting: HashMap<usize, R> = HashMap::new();
        let mut want = 0;
        for (i, result) in receiver {
            waiting.insert(i, result);
            while let Some(result) = waiting.remove(&want) {
                absorb(result);
                want += 1;
            }
        }
    });
}

/// A `.df` file that `check` lints.
struct DfTarget {
    /// The path as the report shows it: as the person typed it for a named
    /// file, and the path under the walked directory for a configured one.
    display: String,
    /// The path that is read and compared with `PipelineConfig::schema_files`.
    file: PathBuf,
    /// Whether a person named the file. Only such a file may be unconfigured.
    named: bool,
}

/// Whether `file` has the extension `df`, in any case.
fn is_df_file(file: &Path) -> bool {
    file.extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("df"))
}

/// The files of a discovery that are not `.df` files, and the `.df` files.
fn split_named_df(files: Vec<PathBuf>) -> (Vec<PathBuf>, Vec<PathBuf>) {
    files.into_iter().partition(|file| !is_df_file(file))
}

/// The `.df` files that a run over `path` lints: the one that `path` names, or
/// each configured `.df` file below `path` that no `[workspace.sources].exclude`
/// pattern covers. A `.df` file that the walk met and nothing configures is an
/// old dump as likely as a schema: it is not a target.
fn df_targets(path: &Path, discovered: Vec<PathBuf>, config: &PipelineConfig) -> Vec<DfTarget> {
    if path.is_file() {
        return discovered
            .into_iter()
            .map(|file| DfTarget {
                display: file.display().to_string(),
                file,
                named: true,
            })
            .collect();
    }
    let Ok(base) = oxabl_common::canonical_path(path) else {
        return Vec::new();
    };
    let exclude_root = config.exclude_root(path);
    config
        .schema_files
        .iter()
        .filter_map(|file| {
            let canonical = canonical_or_self(file);
            let below = canonical.strip_prefix(&base).ok()?;
            if config
                .source_excludes
                .excludes_path(exclude_root, &canonical)
            {
                return None;
            }
            Some(DfTarget {
                display: path.join(below).display().to_string(),
                file: file.clone(),
                named: false,
            })
        })
        .collect()
}

/// The units of the `.df` files: their findings, as lint findings of the file.
fn df_units(
    pass: &CheckPass<'_>,
    config: &PipelineConfig,
    fs: &dyn oxabl_workspace::FileSystem,
    targets: &[DfTarget],
) -> Vec<Unit> {
    let mut units = Vec::with_capacity(targets.len());
    let configured = |file: &Path| targets.iter().any(|t| !t.named && t.file == file);
    let mut linted = if targets.iter().any(|t| !t.named) {
        oxabl_pipeline::schema_lint::lint_df_files(config, fs, &configured)
    } else {
        Vec::new()
    };
    for target in targets {
        let outcome = if target.named {
            pass.reader
                .read_file(&target.file)
                .map(|stored| {
                    let text = stored.text;
                    let lint =
                        oxabl_pipeline::schema_lint::lint_df_text(config, fs, &target.file, &text);
                    (text, lint)
                })
                .map_err(|e| e.to_string())
        } else {
            match linted.iter().position(|(file, _)| file == &target.file) {
                Some(at) => linted.swap_remove(at).1,
                None => Err("not read".to_string()),
            }
        };
        units.push(df_unit(pass, target, outcome));
    }
    units
}

/// One `.df` file's contribution: its rule findings, like those of an ABL file.
fn df_unit(
    pass: &CheckPass<'_>,
    target: &DfTarget,
    outcome: oxabl_pipeline::schema_lint::DfFileOutcome,
) -> Unit {
    let mut unit = Unit::default();
    let (text, lint) = match outcome {
        Ok(read) => read,
        Err(reason) => {
            unit.output
                .err(format!("error: cannot read {}: {reason}\n", target.display));
            unit.failures.push(CheckJsonFailure {
                path: target.display.clone(),
                reason: format!("cannot read: {reason}"),
            });
            return unit;
        }
    };
    unit.df_checked = true;
    let mut findings = lint.findings;
    findings.sort_by_key(|d| d.span.span.start);
    let collected = findings
        .into_iter()
        .map(|diagnostic| oxabl_analyze::CollectedDiagnostic {
            diagnostic,
            source: oxabl_analyze::DiagnosticSource::Lint,
        })
        .collect();
    let root = Lines::new(text);
    let indexed_path = std::path::absolute(&target.file).unwrap_or_else(|_| target.file.clone());
    report_findings(
        pass,
        &target.display,
        &indexed_path,
        &root,
        CollectedDiagnostics::new(collected),
        None,
        &mut unit,
    );
    unit
}

/// Apply the baseline to one file's findings, then print them (text mode) and
/// add them to the report rows.
fn report_findings(
    pass: &CheckPass<'_>,
    display: &str,
    indexed_path: &Path,
    root: &Rc<Lines<'_>>,
    reported: CollectedDiagnostics,
    includers: Option<&CheckJsonIncluders>,
    unit: &mut Unit,
) {
    let source = root.text();
    let quiet = pass.quiet();
    // Before the baseline filter: the number of a repeated finding counts the
    // recorded ones too.
    let mut prints = if pass.fingerprints {
        baseline::fingerprints(source, &reported)
    } else {
        Vec::new()
    };
    let reported = match pass.baseline {
        Some(run) => run.filter(indexed_path, source, reported, &mut prints),
        None => reported,
    };
    if reported.diagnostics.is_empty() {
        return;
    }
    let labels = label_files(display, &reported.label_files);
    let places = LabelPlaces::new(
        (ROOT_FILE_ID, display.to_string(), Some(Rc::clone(root))),
        &labels,
    );
    if !quiet {
        let resolver = places.resolver();
        match includers.filter(|found| found.count > 0 || found.unknown > 0) {
            // The note follows its own finding, so each one renders alone.
            Some(found) => {
                for collected in reported.all() {
                    let one = std::slice::from_ref(&collected.diagnostic);
                    unit.output.out(render_diagnostics(one, &resolver));
                    unit.output.out(includers_note(found));
                }
            }
            None => {
                let rendered: Vec<Diagnostic> =
                    reported.all().map(|c| c.diagnostic.clone()).collect();
                unit.output.out(render_diagnostics(&rendered, &resolver));
            }
        }
    }
    let mut prints = prints.into_iter();
    for collected in reported.all() {
        let mut row = check_json_diagnostic(display, root.map(), collected, Some(&places));
        row.fingerprint = prints.next();
        row.includers = includers.cloned();
        unit.diagnostics.push(row);
    }
}

/// The text line for a finding in an include that others include.
fn includers_note(found: &CheckJsonIncluders) -> String {
    let plural = |n: usize| if n == 1 { "file" } else { "files" };
    let unknown = format!(
        "the includes of {} checked {} are not known",
        found.unknown,
        plural(found.unknown)
    );
    match (found.count, found.unknown) {
        (count, 0) => format!(
            "  note: included by {count} {}, e.g. {}\n",
            plural(count),
            found.first.join(", ")
        ),
        (0, _) => format!("  note: includers not known: {unknown}\n"),
        (count, _) => format!(
            "  note: included by at least {count} {}, e.g. {}; {unknown}\n",
            plural(count),
            found.first.join(", ")
        ),
    }
}

/// How many includer sites a finding lists.
const INCLUDERS_SHOWN: usize = 3;

/// A `{...}` site in a program that includes a file.
#[derive(PartialEq, Eq, PartialOrd, Ord)]
struct IncluderSite {
    path: String,
    line: usize,
}

#[derive(Default)]
struct Found {
    count: usize,
    first: Vec<IncluderSite>,
}

impl Found {
    /// Keep the `INCLUDERS_SHOWN` smallest sites, whatever the order of `add`.
    fn add(&mut self, site: IncluderSite) {
        self.count += 1;
        let at = self.first.partition_point(|shown| shown < &site);
        if at < INCLUDERS_SHOWN {
            self.first.insert(at, site);
            self.first.truncate(INCLUDERS_SHOWN);
        }
    }
}

fn canonical_or_self(path: &Path) -> PathBuf {
    oxabl_common::canonical_path(path).unwrap_or_else(|_| path.to_path_buf())
}

/// The programs that include each include file of the walk, by canonical path.
#[derive(Default)]
struct Includers {
    found: HashMap<PathBuf, Found>,
    /// The roots whose includes are not known: unread, failed, or with an
    /// include that did not arrive.
    unknown: usize,
}

impl Includers {
    /// What `file` has: no includer among the checked files gives a count of 0.
    fn of(&self, file: &Path) -> CheckJsonIncluders {
        let mut out = CheckJsonIncluders {
            unknown: self.unknown,
            ..CheckJsonIncluders::default()
        };
        if let Some(found) = self.found.get(&canonical_or_self(file)) {
            out.count = found.count;
            out.first = found
                .first
                .iter()
                .map(|site| format!("{}:{}", site.path, site.line))
                .collect();
        }
        out
    }
}

/// Collects, root by root, which of the walk's include files each one reads.
struct IncludersBuilder {
    wanted: HashSet<PathBuf>,
    canonical: HashMap<PathBuf, PathBuf>,
    found: Includers,
    /// The roots of the walk not yet added.
    pending: usize,
}

impl IncludersBuilder {
    /// A builder for a walk of `roots` roots. A root never added counts as
    /// unknown.
    fn new<'p>(include_files: impl Iterator<Item = &'p Path>, roots: usize) -> Self {
        IncludersBuilder {
            wanted: include_files.map(canonical_or_self).collect(),
            canonical: HashMap::new(),
            found: Includers::default(),
            pending: roots,
        }
    }

    /// Add a root and the includes it read, each with the line of its site. A
    /// root counts once for a file, with its first site.
    fn add(&mut self, root: &str, includes: Vec<(PathBuf, usize)>) {
        self.pending -= 1;
        let mut seen: HashSet<PathBuf> = HashSet::new();
        for (path, line) in includes {
            let key = self
                .canonical
                .entry(path)
                .or_insert_with_key(|path| canonical_or_self(path));
            if !self.wanted.contains(key) || !seen.insert(key.clone()) {
                continue;
            }
            self.found
                .found
                .entry(key.clone())
                .or_default()
                .add(IncluderSite {
                    path: root.to_string(),
                    line,
                });
        }
    }

    fn finish(mut self) -> Includers {
        self.found.unknown = self.pending;
        self.found
    }
}

/// Count `diagnostics` and `include_diagnostics` per rule and per file. Rules
/// and files go by count, then by name; `top` files are listed.
fn summarize(
    diagnostics: &[CheckJsonDiagnostic],
    include_diagnostics: &[CheckJsonIncludeFinding],
    top: usize,
) -> CheckJsonSummary {
    let mut rules: HashMap<&str, usize> = HashMap::new();
    // A file goes by its canonical path and is shown as first spelled: an
    // include row and a fragment row spell one file two ways. Each canonical
    // path has an id, so a row costs no path clone.
    let mut spelled: HashMap<&str, usize> = HashMap::new();
    let mut ids: HashMap<PathBuf, usize> = HashMap::new();
    // The first spelling of each id and its count.
    let mut files: Vec<(&str, usize)> = Vec::new();
    let mut seen: HashSet<(usize, &str, u32, u32)> = HashSet::new();
    let rows = diagnostics
        .iter()
        .map(|d| (false, d.code.as_str(), d.path.as_str(), &d.span))
        .chain(
            include_diagnostics
                .iter()
                .map(|d| (true, d.code.as_str(), &*d.path, &d.span)),
        );
    let mut findings = 0;
    for (in_include, code, path, span) in rows {
        let id = *spelled.entry(path).or_insert_with(|| {
            let next = ids.len();
            *ids.entry(canonical_or_self(Path::new(path)))
                .or_insert(next)
        });
        // A finding in an include counts once, whatever the number of
        // includers and whether the fragment's own run reports it too.
        if !seen.insert((id, code, span.start, span.end)) && in_include {
            continue;
        }
        findings += 1;
        *rules.entry(code).or_default() += 1;
        if id == files.len() {
            files.push((path, 0));
        }
        files[id].1 += 1;
    }
    let files: HashMap<&str, usize> = files.into_iter().collect();
    let file_total = files.len();
    CheckJsonSummary {
        findings,
        files: file_total,
        by_rule: ranked(rules)
            .into_iter()
            .map(|(code, count)| CheckJsonRuleCount { code, count })
            .collect(),
        baselined: None,
        by_file: ranked(files)
            .into_iter()
            .take(top)
            .map(|(path, count)| CheckJsonFileCount { path, count })
            .collect(),
    }
}

/// The text of `--summary`. A run with no finding prints nothing: the run's
/// "no findings" line says so.
fn render_summary(summary: &CheckJsonSummary) -> String {
    let baselined = summary
        .baselined
        .as_ref()
        .map_or_else(String::new, render_baselined);
    if summary.findings == 0 {
        return baselined;
    }
    let mut out = format!(
        "{} {} in {} {}\n\nby rule:\n",
        summary.findings,
        if summary.findings == 1 {
            "finding"
        } else {
            "findings"
        },
        summary.files,
        if summary.files == 1 { "file" } else { "files" },
    );
    for rule in &summary.by_rule {
        out.push_str(&format!("  {:>7}  {}\n", rule.count, rule.code));
    }
    let shown = summary.by_file.len();
    if shown < summary.files {
        out.push_str(&format!("\nby file (top {shown} of {}):\n", summary.files));
    } else {
        out.push_str("\nby file:\n");
    }
    for file in &summary.by_file {
        out.push_str(&format!("  {:>7}  {}\n", file.count, file.path));
    }
    if !baselined.is_empty() {
        out.push('\n');
    }
    out + &baselined
}

fn render_baselined(baselined: &CheckJsonBaselined) -> String {
    if baselined.findings == 0 {
        return String::new();
    }
    let mut out = format!(
        "{} baselined {} in {} {}\n\nbaselined by rule:\n",
        baselined.findings,
        if baselined.findings == 1 {
            "finding"
        } else {
            "findings"
        },
        baselined.directories,
        if baselined.directories == 1 {
            "directory"
        } else {
            "directories"
        },
    );
    for rule in &baselined.by_rule {
        out.push_str(&format!("  {:>7}  {}\n", rule.count, rule.code));
    }
    let shown = baselined.by_directory.len();
    if shown < baselined.directories {
        out.push_str(&format!(
            "\nbaselined by directory (top {shown} of {}):\n",
            baselined.directories
        ));
    } else {
        out.push_str("\nbaselined by directory:\n");
    }
    for directory in &baselined.by_directory {
        out.push_str(&format!("  {:>7}  {}\n", directory.count, directory.path));
    }
    out
}

/// An include file seen by `--include-findings`: its text, and its spelling
/// for a relative and for an absolute root.
struct IncludeFile {
    text: Option<Rc<Lines<'static>>>,
    spelled: [Option<Arc<str>>; 2],
}

/// Include files read for `--include-findings`, each read and spelled at most
/// once per worker, however many findings and chain steps name it.
struct IncludeFiles {
    decoding: SourceDecoding,
    index: HashMap<PathBuf, usize>,
    files: Vec<IncludeFile>,
    /// The working directory, asked for on the first relative spelling.
    cwd: OnceCell<Option<PathBuf>>,
}

impl IncludeFiles {
    fn new(decoding: SourceDecoding) -> Self {
        IncludeFiles {
            decoding,
            index: HashMap::new(),
            files: Vec::new(),
            cwd: OnceCell::new(),
        }
    }

    /// The spelling of `path` in a report whose root prints as `root`
    /// (`display_path::spell`), and the text of the file, from one lookup.
    fn get_spelled(&mut self, path: &Path, root: &str) -> (Arc<str>, Option<Rc<Lines<'static>>>) {
        let relative = Path::new(root).is_relative();
        let cwd = relative
            .then(|| self.cwd.get_or_init(display_path::normalized_cwd))
            .and_then(Option::as_deref);
        let file = include_file(&mut self.index, &mut self.files, self.decoding, path);
        let spelled = file.spelled[usize::from(relative)]
            .get_or_insert_with(|| display_path::spell_from(path, relative, cwd).into());
        (Arc::clone(spelled), file.text.clone())
    }
}

/// The file at `path`, read the first time. One hash of the path.
fn include_file<'a>(
    index: &mut HashMap<PathBuf, usize>,
    files: &'a mut Vec<IncludeFile>,
    decoding: SourceDecoding,
    path: &Path,
) -> &'a mut IncludeFile {
    let at = match index.get(path) {
        Some(&at) => at,
        None => {
            let text = read_source(path, decoding).ok().map(Lines::new);
            files.push(IncludeFile {
                text,
                spelled: [None, None],
            });
            index.insert(path.to_path_buf(), files.len() - 1);
            files.len() - 1
        }
    };
    &mut files[at]
}

/// Write `text` to `out` in the encoding `stored` was read in, so `--stdout`
/// hands back the bytes a file would hold.
fn write_stored(
    stored: &oxabl_workspace::DecodedSource,
    text: &str,
    out: &mut impl std::io::Write,
) -> std::io::Result<()> {
    out.write_all(&stored.encode(text)?)
}

/// Replace the file at `path` with `bytes` through a temporary file next to it
/// and a rename, so a crash or a full disk leaves the old file whole. A symlink
/// stays a link and its target is replaced; the mode is kept. The file must be
/// writable, as for a write in place: a rename does not look at the write bit of
/// the file it replaces. The new file belongs to the user who runs the command
/// (owner, group and ACLs of the old file are not copied), and a hard link to the
/// old file keeps the old text.
fn write_atomic(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    stage_atomic(path, bytes)?.commit()
}

/// A file written next to the one it will replace, with the mode of that file.
/// Nothing has changed until [`Staged::commit`] renames it. A crash before
/// that leaves the old file whole and this file behind as `.NAME.oxabl-PID.tmp`.
struct Staged {
    tmp: PathBuf,
    real: PathBuf,
}

impl Staged {
    /// Put the file in place with one rename.
    fn commit(self) -> std::io::Result<()> {
        let renamed = std::fs::rename(&self.tmp, &self.real);
        if renamed.is_err() {
            self.discard();
        }
        renamed
    }

    /// Remove the file without replacing anything.
    fn discard(&self) {
        drop(std::fs::remove_file(&self.tmp));
    }
}

/// The first half of [`write_atomic`]: everything but the rename.
fn stage_atomic(path: &Path, bytes: &[u8]) -> std::io::Result<Staged> {
    use std::io::Write as _;
    stage_atomic_with(path, |file| file.write_all(bytes))
}

/// [`stage_atomic`] for a file that is written as its content is made.
fn stage_atomic_with(
    path: &Path,
    content: impl FnOnce(&mut std::fs::File) -> std::io::Result<()>,
) -> std::io::Result<Staged> {
    let real = oxabl_common::canonical_path(path)?;
    // Opens with no truncation: only the permission check matters.
    drop(std::fs::OpenOptions::new().write(true).open(&real)?);
    let mode = std::fs::metadata(&real)?.permissions();
    let name = real.file_name().map(|n| n.to_string_lossy().into_owned());
    let tmp = real.with_file_name(format!(
        ".{}.oxabl-{}.tmp",
        name.unwrap_or_default(),
        std::process::id()
    ));
    let written = (|| {
        let mut file = std::fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&tmp)?;
        content(&mut file)?;
        file.set_permissions(mode)?;
        file.sync_all()
    })();
    match written {
        Ok(()) => Ok(Staged { tmp, real }),
        Err(error) => {
            drop(std::fs::remove_file(&tmp));
            Err(error)
        }
    }
}

/// The text of the source file at `path`, decoded as `decoding`.
fn read_source(path: &Path, decoding: SourceDecoding) -> std::io::Result<String> {
    decoding.read_file(path).map(|source| source.text)
}

/// `path:line:col` of a reference at `at` in `text`, or just `path` when the
/// text is not known.
fn site_label(path: &str, text: Option<&Lines<'_>>, at: Option<oxabl_ast::Span>) -> String {
    match (text, at) {
        (Some(text), Some(at)) => {
            let (line, column) = text.map().lookup(at.start as usize);
            format!("{path}:{line}:{column}")
        }
        (_, None) => format!("{path} (`{{&...}}` substitution)"),
        _ => path.to_string(),
    }
}

/// Print (text mode) and collect (JSON rows) the findings in includes that
/// `root`'s expansion produced.
///
/// Positions come from the physical include file, read from disk. A file that
/// cannot be read keeps its byte span and loses line and column.
fn report_include_findings<'a>(
    root: &str,
    root_source: &Rc<Lines<'_>>,
    found: impl Iterator<Item = &'a oxabl_analyze::IncludeOriginDiagnostic>,
    label_files_of_root: &[oxabl_analyze::LabelFile],
    texts: &mut IncludeFiles,
    json_output: bool,
    unit: &mut Unit,
) {
    let mut found = found.peekable();
    if found.peek().is_none() {
        return;
    }
    let labels = label_files(root, label_files_of_root);
    let root_name: Arc<str> = root.into();
    for finding in found {
        let (display, text) = texts.get_spelled(&finding.path, root);
        let diagnostic = &finding.diagnostic;
        let mut places = LabelPlaces::new(
            (diagnostic.span.file, display.to_string(), text.clone()),
            &labels,
        );
        places
            .files
            .push((ROOT_FILE_ID, root.to_string(), Some(Rc::clone(root_source))));
        if !json_output {
            let resolver = places.resolver();
            unit.output.out(render_diagnostics(
                std::slice::from_ref(diagnostic),
                &resolver,
            ));
            for expansion in &finding.expansions {
                // Each site is in the file that wrote it: the root, then the
                // include before it in the chain.
                let mut previous: (Arc<str>, Option<Rc<Lines<'_>>>) =
                    (Arc::clone(&root_name), Some(Rc::clone(root_source)));
                let mut via = Vec::new();
                for step in &expansion.chain {
                    via.push(site_label(&previous.0, previous.1.as_deref(), step.site));
                    previous = texts.get_spelled(&step.path, root);
                }
                let nth = if expansion.occurrences > 1 {
                    format!(
                        " (expansion {} of {})",
                        expansion.occurrence, expansion.occurrences
                    )
                } else {
                    String::new()
                };
                unit.output.out(format!(
                    "  note: in the compilation unit of {root}, not a workspace-wide result; \
                     reached through {}{nth}\n",
                    via.join(" -> ")
                ));
            }
        }
        let resolved = text
            .as_deref()
            .map(|text| position::resolve_diagnostic(text.map(), diagnostic));
        let expansions = finding
            .expansions
            .iter()
            .map(|expansion| {
                let mut previous: Option<Rc<Lines<'_>>> = Some(Rc::clone(root_source));
                let chain = expansion
                    .chain
                    .iter()
                    .map(|step| {
                        let position = match (&previous, step.site) {
                            (Some(text), Some(at)) => Some(text.map().lookup(at.start as usize)),
                            _ => None,
                        };
                        let (path, text) = texts.get_spelled(&step.path, root);
                        previous = text;
                        CheckJsonChainStep {
                            path,
                            site: step.site.map(|at| CheckJsonSpan {
                                start: at.start,
                                end: at.end,
                            }),
                            line: position.map(|(line, _)| line),
                            column: position.map(|(_, column)| column),
                        }
                    })
                    .collect();
                CheckJsonExpansion {
                    occurrence: expansion.occurrence,
                    occurrences: expansion.occurrences,
                    chain,
                }
            })
            .collect();
        unit.include_diagnostics.push(CheckJsonIncludeFinding {
            path: display,
            root: Arc::clone(&root_name),
            scope: "compilation-unit",
            code: diagnostic.code.0.to_string(),
            severity: diagnostic.severity.as_str(),
            source: finding.source.as_str(),
            message: diagnostic.message.clone(),
            help: diagnostic.help.clone(),
            span: CheckJsonSpan {
                start: diagnostic.span.span.start,
                end: diagnostic.span.span.end,
            },
            start: resolved.map(|r| r.start.into()),
            end: resolved.map(|r| r.end.into()),
            related: places.rows(diagnostic),
            expansions,
        });
    }
}

/// Render one collected diagnostic into `check`'s JSON entry, deriving line and
/// column through the shared position helper (R13) rather than a second
/// hand-rolled `SourceMap::lookup` pair.
///
/// An include-origin span resolves against the wrong text, so its position is
/// omitted rather than fabricated — the byte span still travels.
fn check_json_diagnostic(
    path: &str,
    map: &SourceMap,
    collected: &oxabl_analyze::CollectedDiagnostic,
    places: Option<&LabelPlaces>,
) -> CheckJsonDiagnostic {
    let d = &collected.diagnostic;
    let resolved = (d.span.file == ROOT_FILE_ID).then(|| position::resolve_diagnostic(map, d));
    CheckJsonDiagnostic {
        path: path.to_string(),
        code: d.code.0.to_string(),
        severity: d.severity.as_str(),
        source: collected.source.as_str(),
        message: d.message.clone(),
        help: d.help.clone(),
        span: CheckJsonSpan {
            start: d.span.span.start,
            end: d.span.span.end,
        },
        start: resolved.map(|r| r.start.into()),
        end: resolved.map(|r| r.end.into()),
        related: places.map(|p| p.rows(d)).unwrap_or_default(),
        includers: None,
        fingerprint: None,
        fixes: if places.is_some() {
            check_json_fixes(path, map, d)
        } else {
            Vec::new()
        },
    }
}

/// The fixes of a finding of the checked file. A fix with an edit outside that
/// file is left out.
fn check_json_fixes(path: &str, map: &SourceMap, d: &Diagnostic) -> Vec<CheckJsonFix> {
    d.fixes
        .iter()
        .filter(|fix| {
            !fix.edits.is_empty() && fix.edits.iter().all(|e| e.span.file == ROOT_FILE_ID)
        })
        .map(|fix| CheckJsonFix {
            title: fix.title.clone(),
            preferred: fix.preferred,
            edits: fix
                .edits
                .iter()
                .map(|edit| {
                    let resolved = position::resolve_file_span(map, &edit.span);
                    CheckJsonEdit {
                        path: path.to_string(),
                        span: CheckJsonSpan {
                            start: edit.span.span.start,
                            end: edit.span.span.end,
                        },
                        start: resolved.start.into(),
                        end: resolved.end.into(),
                        new_text: edit.new_text.clone(),
                    }
                })
                .collect(),
        })
        .collect()
}

/// `oxabl analyze`: dump one file's resolved semantic model, in the versioned
/// envelope or as text.
///
/// Like `check`, this orchestrates nothing itself (R12) — it resolves
/// configuration once, drives [`LintPipeline`], and renders. Unlike `check` it is
/// single-file, and it **exits 0 whatever it finds** (KTD9): introspection, not a
/// gate. See the subcommand's own docs for the full exit-code list.
///
/// # Two channels, and why the envelope no longer omits one
///
/// The preprocessor coverage warnings and the unjudged-symbol note still go to
/// **stderr** — they qualify the run rather than being results of it, and a human
/// reading a piped dump needs them out of the way of the document. They are also
/// sections of the document now (`preproc` and `coverage`), emitted by the library
/// like every other section. Before, the CLI spliced both keys into the finished
/// JSON, which made them invisible to `--format text` and unversioned; the stderr
/// lines are the human channel and were never a substitute for that.
fn run_analyze(
    path: &Path,
    format: &str,
    no_lint: bool,
    preprocess: bool,
    include_paths: &[PathBuf],
    schema_path: Option<&Path>,
) -> ExitCode {
    // One resolution for every configured surface — include paths, lint
    // severities, and the schema — instead of the three independent `resolved_*`
    // calls this used to make, which parsed `oxabl.toml` once each and could each
    // report the same malformed file. Warnings are non-fatal data (R7): an
    // unreadable `.df` and a broken config both degrade to a default and say so
    // without moving the exit code.
    let overrides = ConfigOverrides {
        include_paths: include_paths.to_vec(),
        schema_path: schema_path.map(Path::to_path_buf),
        style: None,
        ..ConfigOverrides::from_environment()
    };
    let (config, warnings) = PipelineConfig::resolve(path, &overrides);
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }

    let fs = source_note::file_system(&config, path);
    let source = match fs.read(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("error: cannot read {}: {e}", path.display());
            return ExitCode::from(2);
        }
    };

    // Guarded (R20): a panic in the shared pipeline is reported as this file's
    // failure, not an unwind out of the subcommand with a raw backtrace. Aborting
    // is right here — there is exactly one file — which is why `check`'s
    // continue-the-walk rule (R24) is `check`'s alone.
    // The classes of the include paths, walked when a finding asks for them,
    // so that `analyze` reports what `check` reports.
    let classes = oxabl_daemon::completion::WalkedCatalog::new(&fs)
        .with_excludes(config.config_root.clone(), config.source_excludes.clone());
    let run = LintPipeline::new(&config, &fs)
        .with_preprocess(preprocess)
        .with_class_catalog(&classes);
    // The analysed file's identity, absolutized for the same reason `check`'s is:
    // it must be spelled the way a name lookup spells a candidate, or the file
    // fails to exclude itself.
    let analysed = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
    let file_run = run.with_file(analysed);
    // The two phases by hand rather than `run`, so the dependency section is built
    // from *this* expansion and model instead of costing a second analysis. The
    // guard `run` would have applied is applied here.
    let phases = oxabl_common::catch_panic(|| {
        let expansion = file_run.expand(&source);
        let collected = file_run.collect(&expansion);
        (expansion, collected)
    });
    let (expansion, result) = match phases {
        Ok(phases) => phases,
        Err(panic) => {
            eprintln!("error: analysis failed on {}: {panic}", path.display());
            return ExitCode::from(4);
        }
    };
    if let Some(panic) = result.failure() {
        eprintln!("error: analysis failed on {}: {panic}", path.display());
        return ExitCode::from(4);
    }

    // `--no-lint` is a **filter on the result**, not a skipped run: the envelope
    // still wants the model, so the shared `excluding_source` drops the
    // lint-sourced entries and leaves parse, semantic, and preprocessor ones
    // alone. `check --no-lint` means the same thing by the same mechanism (A1): it
    // also runs the pipeline — the only source of the parse and semantic
    // diagnostics that gate regardless — and filters the reported set.
    let collected = if no_lint {
        result.excluding_source(oxabl_analyze::DiagnosticSource::Lint)
    } else {
        result.diagnostics().clone()
    };

    let sem = match result.semantic() {
        Some(sem) => sem,
        None => {
            // Fatal preprocessing failure: no model to dump. Not reachable from
            // any ABL input today — the preprocessor only fails fatally when it
            // emits an error *and* produces an empty span tree — but the arm is
            // real and reported distinctly rather than collapsed into success.
            let msg = collected
                .by_source(oxabl_analyze::DiagnosticSource::Preproc)
                .next()
                .map(|c| c.diagnostic.message.as_str())
                .unwrap_or("unknown");
            eprintln!("error: preprocessing failed: {msg}");
            return ExitCode::from(3);
        }
    };

    // The human channel, unchanged: loud unresolvable-include / preprocessor
    // diagnostics rendered with a position and a snippet, and the coverage note
    // saying how much of the file the count-gated rules could not judge. The
    // envelope carries both facts as well; neither replaces the other.
    let mut notes = Output::default();
    surface_collected_preproc(path, &Lines::new(&*source), &collected, &mut notes);
    if !surface_source_context(sem, &mut notes) {
        surface_unjudged_symbols(sem, &mut notes);
    }
    notes.flush();

    // The typed dependency edges for this file. An edge set the analysis could not
    // produce yields an empty section rather than a missing key: `index revision:
    // 0` is how the document says nothing was looked at.
    let dependencies = file_run
        .edges_of(&expansion, &result)
        .map(|edges| oxabl_pipeline::dependency_section(&edges, sem.index_revision.raw()))
        .unwrap_or_default();

    match format {
        "json" => {
            let v = dump_json_with_diagnostics(sem, &collected, &dependencies);
            match serde_json::to_string_pretty(&v) {
                Ok(s) => println!("{s}"),
                Err(e) => {
                    eprintln!("error: json serialize: {e}");
                    return ExitCode::from(6);
                }
            }
        }
        "text" => {
            print!(
                "{}",
                dump_text_with_diagnostics(sem, &collected, &dependencies)
            );
        }
        other => {
            eprintln!("error: unsupported format `{other}` (use `json` or `text`)");
            return ExitCode::from(7);
        }
    }

    ExitCode::SUCCESS
}

/// The parse-conformance walk: discover ABL roots under `path`, parse each one
/// (optionally through the preprocessor), and render the pass/fail report.
///
/// Exit codes: `0` when every file parsed, `1` when any file failed (parse
/// error, I/O error, or a contained lexer panic), `2` for a usage problem — a
/// path that does not exist or a directory with no ABL roots in it. `--json`
/// adds `6` for a serialization failure, matching `analyze`'s contract.
fn run_conformance(
    path: &Path,
    json_output: bool,
    preprocess: bool,
    include_paths: &[PathBuf],
    debug: bool,
    jobs: usize,
) -> ExitCode {
    // Discovery through the shared walker, the same one `check` and `format` use:
    // an explicitly named file is accepted whatever its extension, a directory is
    // walked under the root-extension policy. That is exactly what this walk
    // wants — it accepts a single named root the same way — so it has no reason to
    // keep a private copy.
    let files = match discover_path(path) {
        Ok(files) => files,
        Err(e) => {
            eprintln!("Error: {e}");
            return ExitCode::from(2);
        }
    };

    if files.is_empty() {
        eprintln!("No ABL files found in {}", path.display());
        return ExitCode::from(2);
    }

    // Merge CLI `-I` flags with any auto-discovered `oxabl.toml` include paths —
    // through the shared resolution (D3), which is where that derivation now lives
    // for every client. `oxabl_workspace::resolved_include_paths` reimplemented it
    // line-for-line, so the two could disagree about PROPATH order or anchoring
    // while looking identical; it is gone, and this was its last caller.
    //
    // The schema-free resolution because a parse-conformance walk has no use for a
    // `.df`, and a malformed config degrades to flags-only with one warning, as
    // before: this command reports what oxabl can parse, not whether the caller's
    // configuration is right.
    // The source encoding is configuration too, so the walk resolves it with or
    // without preprocessing.
    let path_config = {
        let overrides = ConfigOverrides {
            include_paths: if preprocess {
                include_paths.to_vec()
            } else {
                Vec::new()
            },
            ..ConfigOverrides::from_environment()
        };
        let (config, warnings) = PipelineConfig::resolve_style_only(path, &overrides);
        for warning in &warnings {
            eprintln!("warning: {warning}");
        }
        config
    };
    let effective_paths = &path_config.include_paths;

    if !json_output {
        eprintln!("Found {} ABL files", files.len());
        if preprocess {
            eprintln!(
                "Preprocessing enabled with {} include path(s)",
                effective_paths.len()
            );
        }
    }

    // Debug mode: use parse_program() with error recovery and show AST context
    if debug {
        let real_fs = source_note::file_system(&path_config, path);
        for file in &files {
            run_debug_parse(file, preprocess, &real_fs, &path_config);
        }
        return ExitCode::SUCCESS;
    }

    // Set up progress bar
    let progress = ProgressBar::new(files.len() as u64);
    if json_output {
        progress.set_draw_target(indicatif::ProgressDrawTarget::hidden());
    } else {
        progress.set_style(
            ProgressStyle::default_bar()
                .template("[{bar:40}] {pos}/{len}")
                .expect("valid progress template")
                .progress_chars("=> "),
        );
    }

    // Set up filesystem for preprocessing
    let real_fs = source_note::file_system(&path_config, path);

    // Parse all files, on `jobs` threads, reported in file order.
    let start = Instant::now();
    let mut results = Vec::with_capacity(files.len());
    in_task_order(
        jobs.min(files.len()),
        &files,
        (),
        || (),
        |(), file| {
            if preprocess {
                parse_file_with_preprocess(file, &real_fs, &path_config)
            } else {
                (parse_file(file, &real_fs), String::new())
            }
        },
        |(result, messages)| {
            eprint!("{messages}");
            results.push(result);
            progress.inc(1);
        },
    );

    progress.finish_and_clear();
    let elapsed = start.elapsed();

    // Render report
    if json_output {
        // A serialization failure is reported and propagated, not panicked on —
        // same exit code (6) `analyze` uses for the same failure.
        if let Err(code) = render_json_report(&results, elapsed.as_secs_f64()) {
            return code;
        }
    } else {
        render_human_report(&results, elapsed.as_secs_f64());
    }

    // Exit code
    let has_failures = results.iter().any(|r| !matches!(r, FileResult::Success));
    if has_failures {
        ExitCode::from(1)
    } else {
        ExitCode::SUCCESS
    }
}

fn parse_file(path: &Path, fs: &EncodedFileSystem) -> FileResult {
    // Read the file
    let source = match fs.read(path) {
        Ok(s) => s,
        Err(e) => {
            return FileResult::IoError {
                path: path.to_path_buf(),
                error: e.to_string(),
            };
        }
    };

    // Parse through the shared guard. `oxabl::try_parse` folds tokenize + parser
    // construction together; a panic anywhere in it is reported as a lexer
    // panic (the historical failure mode) rather than unwinding the walk.
    let program = match oxabl::try_parse(&source) {
        Ok(program) => program,
        Err(_) => {
            return FileResult::LexerPanic {
                path: path.to_path_buf(),
            };
        }
    };

    // Fail-fast reporting: surface the first recovered error, matching the
    // previous `parse_statements` contract.
    match program.first_error() {
        None => FileResult::Success,
        Some(e) => {
            let source_map = SourceMap::new(&source);
            let (line, col) = source_map.lookup(e.span.start as usize);
            FileResult::ParseError {
                path: path.to_path_buf(),
                line,
                col,
                message: e.message.clone(),
            }
        }
    }
}

/// Preprocess and parse one root for `conformance`. The text is the root's
/// rendered loud preprocessor diagnostics, for stderr.
fn parse_file_with_preprocess(
    path: &Path,
    fs: &EncodedFileSystem,
    config: &PipelineConfig,
) -> (FileResult, String) {
    // Read the file
    let source = match fs.read(path).map(|text| text.to_string()) {
        Ok(s) => s,
        Err(e) => {
            let result = FileResult::IoError {
                path: path.to_path_buf(),
                error: e.to_string(),
            };
            return (result, String::new());
        }
    };

    // Preprocess
    let include_paths = config.include_paths_for(Some(path), &source);
    let preprocessor = Preprocessor::new(fs, &include_paths);
    let file_id = ROOT_FILE_ID;
    let preprocessed = match preprocessor.process(file_id, &source) {
        Ok(pf) => pf,
        Err(diags) => {
            // Use the first error diagnostic as the failure message
            let msg = diags
                .first()
                .map(|d| d.message.clone())
                .unwrap_or_else(|| "preprocessing failed".to_string());
            let source_map = SourceMap::new(&source);
            let span_start = diags
                .first()
                .map(|d| d.span.span.start as usize)
                .unwrap_or(0);
            let (line, col) = source_map.lookup(span_start);
            let result = FileResult::ParseError {
                path: path.to_path_buf(),
                line,
                col,
                message: format!("[preprocess] {msg}"),
            };
            return (result, String::new());
        }
    };

    // Surface loud preprocessor diagnostics — errors plus PREPROC007
    // (unresolvable include), PREPROC008 (unterminated include), PREPROC009
    // (valueless predefined name), PREPROC010 (unevaluated condition), PREPROC013
    // (substituted value ending with `~`) and PREPROC002 (unclosed &IF) — so true
    // preproc problems aren't hidden. Other warnings stay quiet.
    let messages = render_preproc_diagnostics(path, &source, file_id, &preprocessed.diagnostics);

    // Get the expanded source text
    let expanded = preprocessed.to_text();

    // Parse the preprocessed source through the shared guard (see `parse_file`).
    let program = match oxabl::try_parse(&expanded) {
        Ok(program) => program,
        Err(_) => {
            let result = FileResult::LexerPanic {
                path: path.to_path_buf(),
            };
            return (result, messages);
        }
    };

    // Fail-fast reporting: surface the first recovered error.
    let result = match program.first_error() {
        None => FileResult::Success,
        Some(e) => {
            // Resolve the virtual offset back to the real source location
            let real_span = preprocessed.resolve(e.span.start);
            let real_file = real_span.file;

            // If the error is in the original file, use the original source for line/col
            if real_file == file_id {
                let source_map = SourceMap::new(&source);
                let (line, col) = source_map.lookup(real_span.span.start as usize);
                FileResult::ParseError {
                    path: path.to_path_buf(),
                    line,
                    col,
                    message: e.message.clone(),
                }
            } else {
                // Error is inside an included file — use expanded source for position
                let source_map = SourceMap::new(&expanded);
                let (line, col) = source_map.lookup(e.span.start as usize);
                FileResult::ParseError {
                    path: path.to_path_buf(),
                    line,
                    col,
                    message: format!("[in include] {}", e.message),
                }
            }
        }
    };
    (result, messages)
}

fn render_human_report(results: &[FileResult], elapsed_secs: f64) {
    let total = results.len();
    let mut passed = 0usize;
    let mut failed = 0usize;
    let mut io_errors = 0usize;
    let mut lexer_panics = 0usize;
    let mut failures: Vec<(&PathBuf, usize, usize, &str)> = Vec::new();
    let mut error_counts: HashMap<&str, usize> = HashMap::new();

    for result in results {
        match result {
            FileResult::Success => passed += 1,
            FileResult::ParseError {
                path,
                line,
                col,
                message,
            } => {
                failed += 1;
                failures.push((path, *line, *col, message));
                *error_counts.entry(message.as_str()).or_insert(0) += 1;
            }
            FileResult::IoError { .. } => io_errors += 1,
            FileResult::LexerPanic { .. } => lexer_panics += 1,
        }
    }

    let success_rate = if total > 0 {
        (passed as f64 / total as f64) * 100.0
    } else {
        0.0
    };
    let files_per_sec = if elapsed_secs > 0.0 {
        total as f64 / elapsed_secs
    } else {
        0.0
    };

    // Summary
    println!();
    println!(
        "Results: {} passed, {} failed ({:.1}% success rate)",
        passed, failed, success_rate
    );
    if io_errors > 0 {
        println!("  I/O errors: {io_errors}");
    }
    if lexer_panics > 0 {
        println!("  Lexer panics: {lexer_panics}");
    }

    // Failure list
    if !failures.is_empty() {
        println!();
        println!("Failures:");
        for (path, line, col, message) in &failures {
            println!("  {}:{}:{}  {}", path.display(), line, col, message);
        }
    }

    // I/O errors
    let io_error_list: Vec<_> = results
        .iter()
        .filter_map(|r| match r {
            FileResult::IoError { path, error } => Some((path, error.as_str())),
            _ => None,
        })
        .collect();
    if !io_error_list.is_empty() {
        println!();
        println!("I/O Errors:");
        for (path, error) in &io_error_list {
            println!("  {}  {}", path.display(), error);
        }
    }

    // Lexer panics
    let panic_list: Vec<_> = results
        .iter()
        .filter_map(|r| match r {
            FileResult::LexerPanic { path } => Some(path),
            _ => None,
        })
        .collect();
    if !panic_list.is_empty() {
        println!();
        println!("Lexer Panics:");
        for path in &panic_list {
            println!("  {}", path.display());
        }
    }

    // Top error patterns
    if !error_counts.is_empty() {
        let mut patterns: Vec<_> = error_counts.into_iter().collect();
        // Ties by text, so the report does not follow the map's random order.
        patterns.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(b.0)));

        println!();
        println!("Top error patterns:");
        for (pattern, count) in patterns.iter().take(10) {
            println!("  {:>5}  {}", count, pattern);
        }
        if patterns.len() > 10 {
            let other_count: usize = patterns.iter().skip(10).map(|(_, c)| c).sum();
            println!("  {:>5}  (other)", other_count);
        }
    }

    // Timing
    println!();
    println!(
        "Total time: {:.1}s ({:.0} files/sec)",
        elapsed_secs, files_per_sec
    );
}

/// Render the conformance report as JSON on stdout.
///
/// Returns `Err(ExitCode)` rather than panicking when the report will not
/// serialize: the caller propagates it so a serialize failure is an exit code
/// (6, as in `analyze`) instead of a backtrace.
fn render_json_report(results: &[FileResult], elapsed_secs: f64) -> Result<(), ExitCode> {
    let total = results.len();
    let mut passed = 0usize;
    let mut failed = 0usize;
    let mut io_errors = 0usize;
    let mut lexer_panics = 0usize;
    let mut failures = Vec::new();
    let mut error_counts: HashMap<String, usize> = HashMap::new();

    for result in results {
        match result {
            FileResult::Success => passed += 1,
            FileResult::ParseError {
                path,
                line,
                col,
                message,
            } => {
                failed += 1;
                failures.push(JsonFailure {
                    path: path.display().to_string(),
                    line: *line,
                    col: *col,
                    message: message.clone(),
                });
                *error_counts.entry(message.clone()).or_insert(0) += 1;
            }
            FileResult::IoError { .. } => io_errors += 1,
            FileResult::LexerPanic { .. } => lexer_panics += 1,
        }
    }

    let success_rate = if total > 0 {
        ((passed as f64 / total as f64) * 1000.0).round() / 10.0
    } else {
        0.0
    };
    let files_per_sec = if elapsed_secs > 0.0 {
        (total as f64 / elapsed_secs * 10.0).round() / 10.0
    } else {
        0.0
    };

    let mut patterns: Vec<_> = error_counts.into_iter().collect();
    // Ties by text, so the report does not follow the map's random order.
    patterns.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));

    let report = JsonReport {
        total,
        passed,
        failed,
        io_errors,
        lexer_panics,
        success_rate,
        elapsed_secs: (elapsed_secs * 100.0).round() / 100.0,
        files_per_sec,
        failures,
        error_patterns: patterns
            .into_iter()
            .map(|(pattern, count)| JsonErrorPattern { pattern, count })
            .collect(),
    };

    match serde_json::to_string_pretty(&report) {
        Ok(s) => {
            println!("{s}");
            Ok(())
        }
        Err(e) => {
            eprintln!("error: json serialize: {e}");
            Err(ExitCode::from(6))
        }
    }
}

fn run_debug_parse(path: &Path, preprocess: bool, fs: &EncodedFileSystem, config: &PipelineConfig) {
    let source = match fs.read(path).map(|text| text.to_string()) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("I/O error: {} — {}", path.display(), e);
            return;
        }
    };

    let parse_source: String = if preprocess {
        let include_paths = config.include_paths_for(Some(path), &source);
        let preprocessor = Preprocessor::new(fs, &include_paths);
        let file_id = ROOT_FILE_ID;
        match preprocessor.process(file_id, &source) {
            Ok(pf) => {
                if !pf.diagnostics.is_empty() {
                    let source_map = SourceMap::new(&source);
                    println!("--- Preprocessor diagnostics ---");
                    for d in &pf.diagnostics {
                        let (line, col) = source_map.lookup(d.span.span.start as usize);
                        println!("  {}:{} [preprocess] {}", line, col, d.message);
                    }
                    println!();
                }
                pf.to_text()
            }
            Err(diags) => {
                eprintln!(
                    "Preprocess error: {} — {}",
                    path.display(),
                    diags
                        .first()
                        .map(|d| d.message.as_str())
                        .unwrap_or("unknown")
                );
                return;
            }
        }
    } else {
        source.clone()
    };

    // In debug mode with preprocessing, dump the expanded source
    if preprocess {
        println!("--- Preprocessed source ---");
        for (i, line) in parse_source.lines().enumerate() {
            println!("{:>5} | {}", i + 1, line);
        }
        println!("--- End preprocessed source ---");
        println!();
    }

    let program = match oxabl::try_parse(&parse_source) {
        Ok(program) => program,
        Err(panic) => {
            eprintln!("Lexer panic: {}: {panic}", path.display());
            return;
        }
    };

    if program.is_ok() {
        println!("OK: {}", path.display());
        return;
    }

    let source_map = SourceMap::new(&parse_source);

    println!("=== {} ===", path.display());
    println!();

    // Show the last N AST statements parsed before the first error
    let show_count = 10;
    let total_stmts = program.statements.len();
    println!(
        "--- Parsed {} statement(s) before error (showing last {}) ---",
        total_stmts,
        show_count.min(total_stmts)
    );
    let start_idx = total_stmts.saturating_sub(show_count);
    if start_idx > 0 {
        println!("  ... ({} earlier statements omitted)", start_idx);
    }
    for (i, stmt) in program.top_level().enumerate().skip(start_idx) {
        let debug_str = format!("{:?}", stmt);
        if debug_str.len() > 200 {
            println!("  [{}] {}...", i, &debug_str[..200]);
        } else {
            println!("  [{}] {}", i, debug_str);
        }
    }

    println!();
    println!("--- {} error(s) ---", program.errors.len());
    for (i, err) in program.errors.iter().enumerate() {
        let (line, col) = source_map.lookup(err.span.start as usize);
        println!("  Error {}: {}:{} — {}", i + 1, line, col, err.message);

        // Show source context around the error (±5 lines)
        let lines: Vec<&str> = parse_source.lines().collect();
        let start_line = line.saturating_sub(6); // 0-indexed, line is 1-indexed
        let end_line = (line + 4).min(lines.len());
        println!();
        for (l, src_line) in lines.iter().enumerate().take(end_line).skip(start_line) {
            let marker = if l + 1 == line { ">>>" } else { "   " };
            println!("  {} {:>5} | {}", marker, l + 1, src_line);
        }
        println!();
    }
}
