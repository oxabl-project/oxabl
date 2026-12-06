//! The generated workspace is deterministic, has the shape its knobs ask for,
//! and every root of it preprocesses and parses with no finding.

use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;
use std::sync::OnceLock;

use oxabl_analyze::DiagnosticSource;
use oxabl_bench::fixtures::{self, in_memory};
use oxabl_bench::generate::{Dist, Hot, Knobs, Preset, Workspace, generate};
use oxabl_common::FileId;
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_pipeline::{FormatPipeline, LintPipeline};
use oxabl_schema::{Schema, parse_df};
use oxabl_semantic::{AnalysisContext, SymbolKind, declare_pass};

/// Every feature of the ERP preset, at a size a test can analyse.
fn small_erp() -> Knobs {
    let erp = Preset::Erp.knobs();
    Knobs {
        programs: 120,
        classes: 40,
        lib_includes: 80,
        chains: 2,
        chain_lines: 80,
        chain_programs: 4,
        root_lines: Dist::Quantiles {
            min: 20,
            p50: 60,
            p90: 200,
            p99: 400,
            max: 600,
        },
        hot: erp
            .hot
            .iter()
            .map(|h| Hot {
                lines: (h.lines / 20).max(20),
                ..*h
            })
            .collect(),
        lib_lines: Dist::Quantiles {
            min: 5,
            p50: 30,
            p90: 80,
            p99: 150,
            max: 200,
        },
        preprocessor_every: 12,
        ref_every: 6,
        shared_producers: 6,
        shared_consumers: 4,
        tables: 50,
        ..erp
    }
}

/// The `erp` workspace, generated once for the tests that read all of it.
fn erp() -> &'static oxabl_bench::generate::Workspace {
    static ERP: OnceLock<oxabl_bench::generate::Workspace> = OnceLock::new();
    ERP.get_or_init(|| generate(&Preset::Erp.knobs()))
}

/// The share of the references that go to the most used 1% of the targets.
fn top_percent_share(targets: &BTreeMap<String, usize>) -> f64 {
    let mut counts: Vec<usize> = targets.values().copied().collect();
    counts.sort_unstable_by(|a, b| b.cmp(a));
    let top = (counts.len() / 100).max(1);
    counts[..top].iter().sum::<usize>() as f64 / counts.iter().sum::<usize>() as f64
}

/// The targets of the lines that start with `prefix`, with their counts: the
/// first word after the prefix, or after `= NEW ` when `prefix` is `NEW`.
fn targets(workspace: &oxabl_bench::generate::Workspace, prefix: &str) -> BTreeMap<String, usize> {
    let mut found = BTreeMap::new();
    for line in workspace.roots().flat_map(|f| f.text.lines()) {
        let rest = if prefix == "NEW" {
            line.split_once("= NEW ").map(|(_, r)| r)
        } else {
            line.trim_start().strip_prefix(prefix)
        };
        if let Some(rest) = rest {
            let name: String = rest
                .chars()
                .take_while(|c| !matches!(c, ' ' | '('))
                .collect();
            // `RUN` also names internal procedures, which have no path.
            if prefix == "NEW" || name.ends_with(".p") {
                *found.entry(name).or_insert(0) += 1;
            }
        }
    }
    found
}

/// The findings of each kind over every root, as `code -> count`, and
/// `format:drift` for each root or include that `oxabl format` would change.
fn findings(knobs: &Knobs) -> BTreeMap<String, usize> {
    let workspace = generate(knobs);
    let dir = Path::new("/gen");
    let (fs, config) = in_memory(&workspace, dir);
    let run = LintPipeline::new(&config, &fs);
    let format = FormatPipeline::new(config.style.clone());
    let mut found = BTreeMap::new();
    for file in workspace
        .files
        .iter()
        .filter(|f| f.root || f.path.ends_with(".i"))
    {
        let outcome = format.format(&file.text);
        assert!(outcome.not_formatted().is_none(), "{} formats", file.path);
        if outcome.changed() {
            if !found.contains_key("format:drift") {
                eprintln!("{}: drifts", file.path);
            }
            *found.entry("format:drift".to_string()).or_insert(0) += 1;
        }
    }
    for root in workspace.roots() {
        let path = dir.join(&root.path);
        let result = run.with_file(&path).run(&root.text);
        assert!(
            result.failure().is_none(),
            "{}: {:?}",
            root.path,
            result.failure()
        );
        // The findings in an include, as the root's run folds them
        // (`include_origin`, which `check --include-findings` reports).
        for d in result.include_origin() {
            let code = format!("include:{}:{:?}", d.source.as_str(), d.diagnostic.code);
            *found.entry(code).or_insert(0) += 1;
        }
        for source in [
            DiagnosticSource::Parse,
            DiagnosticSource::Preproc,
            DiagnosticSource::Semantic,
            DiagnosticSource::Lint,
        ] {
            for d in result.by_source(source) {
                let code = format!("{}:{:?}", source.as_str(), d.diagnostic.code);
                if !found.contains_key(&code) {
                    eprintln!("{}: {code} {}", root.path, d.diagnostic.message);
                }
                *found.entry(code).or_insert(0) += 1;
            }
        }
    }
    found
}

#[test]
fn the_same_knobs_give_the_same_files() {
    let knobs = Preset::Ci.knobs();
    assert_eq!(generate(&knobs), generate(&knobs));
    let other = Knobs {
        seed: knobs.seed + 1,
        ..knobs.clone()
    };
    assert_ne!(generate(&knobs), generate(&other));
}

/// FNV-1a over the path and the text of every file, in order.
fn fingerprint(knobs: &Knobs) -> u64 {
    let mut hash = 0xcbf2_9ce4_8422_2325_u64;
    for file in &generate(knobs).files {
        for byte in file
            .path
            .bytes()
            .chain([0])
            .chain(file.text.bytes())
            .chain([0])
        {
            hash = (hash ^ u64::from(byte)).wrapping_mul(0x0100_0000_01b3);
        }
    }
    hash
}

/// The CodSpeed benches read the `ci` workspace and compare by name, so a
/// change of one byte of it reads as a change of the code. A change of the
/// generator that must change this workspace updates the number on purpose.
#[test]
fn the_ci_workspace_does_not_change() {
    assert_eq!(
        fingerprint(&Preset::Ci.knobs()),
        5_377_428_083_852_799_078,
        "the ci workspace changed"
    );
}

#[test]
fn the_ci_preset_has_its_shape() {
    let s = generate(&Preset::Ci.knobs()).stats();
    assert_eq!(s.roots, 300);
    assert_eq!(s.max_depth, 4);
    assert!(s.top_fan_in[0] > 200, "{:?}", s.top_fan_in);
    assert!(s.max_fan_out >= 30, "{}", s.max_fan_out);
}

/// The numbers measured on a large real workspace (counts only), with the
/// band that the preset must stay inside.
#[test]
fn the_erp_preset_has_the_shape_of_a_large_real_workspace() {
    let workspace = erp();
    let s = workspace.stats();
    let within = |what: &str, got: usize, want: usize, percent: usize| {
        let (lo, hi) = (want * (100 - percent) / 100, want * (100 + percent) / 100);
        assert!(
            (lo..=hi).contains(&got),
            "{what}: {got}, want {want} +-{percent}%"
        );
    };
    assert_eq!(s.roots, 10_386);
    within("files", s.files, 14_800, 5);
    within("bytes", s.bytes, 212_000_000, 8);
    within("lines", s.lines, 5_380_000, 8);
    within("lines per root, p50", s.root_lines.p50, 178, 15);
    within("lines per root, p90", s.root_lines.p90, 718, 15);
    within("lines per root, p99", s.root_lines.p99, 3_151, 15);
    within("direct includes, p90", s.direct_includes.p90, 7, 30);
    within("direct includes, p99", s.direct_includes.p99, 11, 30);
    within("closure, p50", s.closure.p50, 24, 30);
    within("expanded lines, mean", s.expanded_lines.mean, 3_418, 10);
    assert!(s.depth.max <= 6 && s.depth.p99 >= 5, "{:?}", s.depth);
    within("levels of nesting, p50", s.depth.p50, 3, 40);
    within("largest direct fan-in", s.top_direct_fan_in[0], 4_925, 15);
    assert!(
        s.direct_fan_in.p50 <= 2 && s.direct_fan_in.p90 <= 8,
        "{s:?}"
    );
    let c = &s.counts;
    within(
        "&SCOPED-DEFINE and &GLOBAL-DEFINE",
        c.scoped_define + c.global_define,
        4_231,
        20,
    );
    within("&IF", c.if_directive, 2_901, 15);
    within("{&name}", c.name_refs, 40_428, 15);
    within("temp-tables", c.temp_tables, 18_886, 15);
    within("datasets", c.datasets, 233, 25);
    within("classes", c.classes, 2_176, 1);
    within("NEW SHARED", c.new_shared, 2_000, 15);
    assert_eq!(c.producers, 447, "producer files");
    within("DEFINE SHARED", c.define_shared, 545, 20);
    within("FIND", c.find, 93_653, 15);
    within("FOR EACH", c.for_each, 30_471, 15);
    within("RUN", c.run, 71_900, 15);
    within("NEW class", c.new_object, 8_525, 20);
    within("methods", c.methods, 10_752, 15);
    within("procedures", c.procedures, 40_697, 20);
    within("functions", c.functions, 7_237, 15);
    // Real references lean to a few targets (shares from the preset's skew).
    let run = top_percent_share(&targets(workspace, "RUN "));
    let new = top_percent_share(&targets(workspace, "NEW"));
    assert!(run > 0.15, "the top 1% of RUN targets take {run:.3}");
    assert!(new > 0.15, "the top 1% of NEW targets take {new:.3}");
}

/// A class that defines a method of an ancestor again says OVERRIDE, and only
/// then: the AVM rejects either mistake, and so every class below it.
#[test]
fn a_method_of_an_ancestor_is_defined_again_with_override() {
    let workspace = erp();
    // Each class: its parent, and its methods with whether each says OVERRIDE.
    type Class = (Option<String>, Vec<(String, bool)>);
    let mut classes: BTreeMap<String, Class> = BTreeMap::new();
    for file in workspace.files.iter().filter(|f| f.path.ends_with(".cls")) {
        let mut parent = None;
        let mut methods = Vec::new();
        for line in file.text.lines() {
            let line = line.trim();
            if let Some(rest) = line.strip_prefix("CLASS ") {
                parent = rest
                    .split_once(" INHERITS ")
                    .map(|(_, p)| p.trim_end_matches(':').to_string());
            } else if let Some(rest) = line.strip_prefix("METHOD PUBLIC ") {
                let over = rest.starts_with("OVERRIDE ");
                let rest = rest.trim_start_matches("OVERRIDE ");
                let name = rest.split_whitespace().nth(1).unwrap_or("");
                let name = name.split('(').next().unwrap_or("").to_string();
                methods.push((name, over));
            }
        }
        let name = file.path["src/".len()..file.path.len() - ".cls".len()].replace('/', ".");
        classes.insert(name, (parent, methods));
    }
    let mut checked = 0;
    for (name, (parent, methods)) in &classes {
        let mut inherited = BTreeSet::new();
        let mut up = parent.clone();
        while let Some(p) = up {
            let (grand, defined) = &classes[&p];
            inherited.extend(defined.iter().map(|(m, _)| m.clone()));
            up = grand.clone();
        }
        for (method, over) in methods {
            assert_eq!(
                *over,
                inherited.contains(method),
                "{name}.{method}: OVERRIDE is {over}, an ancestor defines it: {}",
                inherited.contains(method)
            );
            checked += usize::from(*over);
        }
    }
    assert!(checked > 1000, "{checked} overrides");
}

#[test]
fn the_launchers_are_nothing_but_includes() {
    let workspace = erp();
    let launchers: Vec<_> = workspace
        .roots()
        .filter(|f| f.text.starts_with("/* Launcher"))
        .collect();
    assert!(launchers.len() > 200, "{} launchers", launchers.len());
    for launcher in launchers.iter().take(50) {
        assert!(
            launcher
                .text
                .lines()
                .all(|l| l.starts_with("/*") || l.starts_with('{')),
            "{}: {}",
            launcher.path,
            launcher.text
        );
        assert!(!launcher.includes.is_empty(), "{}", launcher.path);
    }
    let reads: usize = launchers.iter().map(|f| f.includes.len()).sum();
    assert!(reads / launchers.len() >= 8, "{} reads", reads);
}

#[test]
fn every_shared_definition_has_a_producer() {
    // 120 runnable programs for 6 producers, then strides of 1 and 2.
    for (programs, shared_producers, shared_consumers) in [
        (120, 6, 4),
        (40, 6, 4),
        (14, 6, 4),
        (11, 6, 4),
        (7, 6, 4),
        (3, 6, 4),
        (120, 2, 9),
        (14, 100, 100),
    ] {
        let knobs = Knobs {
            programs,
            shared_producers,
            shared_consumers,
            ..small_erp()
        };
        let workspace = generate(&knobs);
        let programs = workspace.roots().filter(|f| f.path.starts_with("src/"));
        let defined = |access: &str| -> std::collections::BTreeSet<String> {
            workspace
                .roots()
                .flat_map(|f| f.text.lines())
                .filter_map(|l| l.strip_prefix(&format!("DEFINE {access} VARIABLE ")))
                .map(|l| l.split(' ').next().unwrap().to_string())
                .collect()
        };
        let produced = defined("NEW SHARED");
        let consumed = defined("SHARED");
        let missing: Vec<_> = consumed.difference(&produced).collect();
        assert!(
            missing.is_empty(),
            "{} programs: no producer of {missing:?}",
            knobs.programs
        );
        let launchers = (knobs.programs as f64 * knobs.launcher_share) as usize;
        let runnable = knobs.programs - launchers;
        assert_eq!(
            workspace.stats().counts.producers,
            knobs.shared_producers.min(runnable / 2),
            "{} programs",
            knobs.programs
        );
        // No program is both, and none of them is a launcher.
        for f in programs {
            let both = f.text.contains("DEFINE NEW SHARED") && f.text.contains("\nDEFINE SHARED");
            assert!(!both, "{} produces and consumes", f.path);
            if f.text.starts_with("/* Launcher") {
                assert!(!f.text.contains("SHARED"), "{} is a launcher", f.path);
            }
        }
    }
    let workspace = erp();
    let c = &workspace.stats().counts;
    assert_eq!(c.producers, 447);
    // The default preset: producers and consumers on the full list.
    let defined = |access: &str| -> std::collections::BTreeSet<String> {
        workspace
            .roots()
            .flat_map(|f| f.text.lines())
            .filter_map(|l| l.strip_prefix(&format!("DEFINE {access} VARIABLE ")))
            .map(|l| l.split(' ').next().unwrap().to_string())
            .collect()
    };
    assert!(defined("SHARED").is_subset(&defined("NEW SHARED")));
}

#[test]
fn no_root_reads_an_include_twice() {
    let workspace = generate(&small_erp());
    for root in workspace.roots() {
        let mut seen = std::collections::BTreeSet::new();
        let mut stack = root.includes.clone();
        while let Some(id) = stack.pop() {
            assert!(
                seen.insert(id),
                "{} reads {} twice",
                root.path,
                workspace.files[id].path
            );
            stack.extend(&workspace.files[id].includes);
        }
    }
}

/// The hot includes of `knobs` that the roots read, counted once for each root.
fn hot_reads(knobs: &Knobs) -> usize {
    let workspace = generate(knobs);
    workspace
        .roots()
        .map(|root| {
            root.includes
                .iter()
                .filter(|&&id| workspace.files[id].path.starts_with("inc/hot/"))
                .count()
        })
        .sum()
}

#[test]
fn each_root_reports_the_findings_of_the_hot_includes_it_reads() {
    let knobs = Knobs {
        include_findings: 100,
        ..Preset::Ci.knobs()
    };
    let reads = hot_reads(&knobs);
    assert!(reads > 400, "{reads} reads of a hot include");
    let found = findings(&knobs);
    let expected = BTreeMap::from([(
        "include:lint:DiagnosticCode(\"LINT0002\")".to_string(),
        100 * reads,
    )]);
    assert_eq!(found, expected);
}

#[test]
fn every_root_parses_with_no_finding_and_no_drift() {
    for (name, knobs) in [("ci", Preset::Ci.knobs()), ("small erp", small_erp())] {
        let found = findings(&knobs);
        assert!(found.is_empty(), "{name}: {found:?}");
    }
}

/// Every official ABL reserved keyword and every legal prefix abbreviation of
/// one, lowercased, from `resources/abl_reserved_keywords.txt`.
fn reserved_keywords() -> BTreeSet<String> {
    let path = fixtures::resources_dir().join("abl_reserved_keywords.txt");
    let content = std::fs::read_to_string(&path).expect("abl_reserved_keywords.txt");
    let mut reserved = BTreeSet::new();
    for line in content.lines().skip(1) {
        let line = line.trim();
        if line.is_empty() {
            continue;
        }
        let mut parts = line.splitn(2, "  ");
        let name = parts.next().unwrap_or("").trim().to_ascii_lowercase();
        let abbrev = parts
            .next()
            .map(|s| s.trim().to_ascii_lowercase())
            .filter(|s| !s.is_empty());
        if name.is_empty() {
            continue;
        }
        let hyphenated = name.replace(' ', "-");
        reserved.insert(name.clone());
        reserved.insert(hyphenated.clone());
        if let Some(min) = abbrev {
            for (full, prefix) in [(&name, min.clone()), (&hyphenated, min.replace(' ', "-"))] {
                if full.starts_with(&prefix) {
                    for end in prefix.len()..=full.len() {
                        reserved.insert(full[..end].to_string());
                    }
                }
            }
        }
    }
    // `abl_keyword_index.html` spells `CURRENT-DATE` as `CURRENT_DATE`.
    reserved.insert("current_date".to_string());
    assert!(reserved.len() >= 439, "expected official reserved list");
    assert!(reserved.contains("label"));
    assert!(reserved.contains("status"));
    assert!(reserved.contains("def"));
    reserved
}

struct ReservedCheck<'a> {
    reserved: &'a BTreeSet<String>,
    hits: BTreeMap<String, String>,
    checked: usize,
}

impl<'a> ReservedCheck<'a> {
    fn new(reserved: &'a BTreeSet<String>) -> Self {
        Self {
            reserved,
            hits: BTreeMap::new(),
            checked: 0,
        }
    }

    fn check(&mut self, preset: &str, path: &str, kind: &str, name: &str) {
        if name.is_empty() {
            return;
        }
        self.checked += 1;
        let lower = name.to_ascii_lowercase();
        for part in std::iter::once(lower.as_str()).chain(lower.split('.')) {
            if self.reserved.contains(part) {
                self.hits
                    .entry(part.to_string())
                    .or_insert_with(|| format!("{preset}: {path} declares {kind} `{name}`"));
            }
        }
    }

    fn check_schema(&mut self, workspace: &Workspace, preset: &str) {
        let df = workspace.file("schema/app.df").expect("schema/app.df");
        let outcome = parse_df(&df.text, FileId::new(0));
        assert!(
            outcome.diagnostics.is_empty(),
            "{preset}: schema diagnostics {:?}",
            outcome.diagnostics
        );
        assert!(!outcome.tables.is_empty(), "{preset}: empty schema");
        for table in &outcome.tables {
            self.check(preset, &df.path, "table", &table.display_name);
        }
        for pf in &outcome.fields {
            self.check(preset, &df.path, "schema field", &pf.field.display_name);
        }
        for pi in &outcome.indexes {
            self.check(preset, &df.path, "schema index", &pi.index.display_name);
        }
        for seq in &outcome.sequences {
            self.check(preset, &df.path, "sequence", &seq.display_name);
        }
    }

    fn check_declared_symbols(&mut self, workspace: &Workspace, preset: &str) {
        let empty_schema = Schema::default();
        let before = self.checked;
        for file in workspace
            .files
            .iter()
            .filter(|f| f.root || f.path.ends_with(".i"))
        {
            let tokens = tokenize(&file.text);
            let program = Parser::new(&tokens, &file.text).parse_program();
            assert!(
                program.is_ok(),
                "{preset}: {} parse errors: {:?}",
                file.path,
                program.errors
            );
            let ctx =
                AnalysisContext::new(FileId::new(0), &file.text, &empty_schema, &program.pools);
            let (_tree, symbols, _diags, _rev) = declare_pass(program.statements, &ctx);
            for (_id, sym) in symbols.iter() {
                if sym.kind == SymbolKind::BuiltIn {
                    continue;
                }
                let kind = format!("{:?}", sym.kind);
                self.check(preset, &file.path, &kind, sym.name.as_ref());
            }
        }
        assert!(
            self.checked > before,
            "{preset}: no declared symbols checked"
        );
    }

    fn scan_declaration_line(&mut self, line: &str, preset: &str, path: &str) {
        let t = line.trim();
        for (prefix, kind) in [
            ("FIELD ", "field"),
            ("INDEX ", "index"),
            ("DATA-RELATION ", "data-relation"),
            ("PROCEDURE ", "procedure"),
            ("FUNCTION ", "function"),
            ("CLASS ", "class"),
            ("&SCOPED-DEFINE ", "scoped-define"),
            ("&GLOBAL-DEFINE ", "global-define"),
        ] {
            if let Some(rest) = t.strip_prefix(prefix) {
                self.check(preset, path, kind, first_word(rest));
            }
        }
        if t.starts_with("DEFINE ") {
            for (marker, kind) in [
                (" VARIABLE ", "variable"),
                (" PARAMETER ", "parameter"),
                (" PROPERTY ", "property"),
                (" TEMP-TABLE ", "temp-table"),
                (" BUFFER ", "buffer"),
                (" DATASET ", "dataset"),
            ] {
                if let Some((_, rest)) = t.split_once(marker) {
                    self.check(preset, path, kind, first_word(rest));
                }
            }
        }
        if let Some(rest) = t.strip_prefix("METHOD ") {
            let mut words = rest.split_whitespace();
            if let Some(head) = words.nth(2) {
                self.check(preset, path, "method", first_word(head));
            }
        }
        if let Some((_, params)) = t.split_once('(')
            && let Some((inside, _)) = params.split_once(')')
        {
            for param in inside.split(',') {
                let p = param.trim();
                for dir in ["INPUT ", "OUTPUT ", "INPUT-OUTPUT "] {
                    if let Some(rest) = p.strip_prefix(dir) {
                        self.check(preset, path, "parameter", first_word(rest));
                    }
                }
            }
        }
    }

    fn scan_workspace(&mut self, workspace: &Workspace, preset: &str) {
        let before = self.checked;
        self.check_schema(workspace, preset);
        for file in workspace
            .files
            .iter()
            .filter(|f| f.root || f.path.ends_with(".i"))
        {
            for line in file.text.lines() {
                self.scan_declaration_line(line, preset, &file.path);
            }
        }
        assert!(self.checked > before, "{preset}: no declarations scanned");
    }
}

fn first_word(rest: &str) -> &str {
    rest.split(|c: char| c.is_whitespace() || matches!(c, ':' | '(' | '.' | ','))
        .next()
        .unwrap_or("")
}

#[test]
fn no_generated_name_is_a_reserved_keyword() {
    let reserved = reserved_keywords();
    let mut check = ReservedCheck::new(&reserved);
    let ci = generate(&Preset::Ci.knobs());
    let small = generate(&small_erp());
    let medium = generate(&Preset::Medium.knobs());
    check.check_declared_symbols(&ci, "ci");
    check.check_declared_symbols(&small, "small erp");
    check.scan_workspace(&ci, "ci");
    check.scan_workspace(&medium, "medium");
    check.scan_workspace(erp(), "erp");
    assert!(
        check.hits.is_empty(),
        "generated reserved keyword names: {:#?}",
        check.hits
    );
}
