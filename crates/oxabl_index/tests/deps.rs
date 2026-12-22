//! The typed dependency edge set (R2, R3, R15).
//!
//! These drive the builder with hand-supplied include sets, which is the whole
//! point of it taking its inputs from the caller: real includes, cycles, the depth
//! cap, and a loaded schema over a real filesystem need the preprocessor, and this
//! crate must not depend on it. That coverage lives in `oxabl_pipeline`, where all
//! three inputs exist at once.

use std::path::{Path, PathBuf};

use oxabl_ast::Span;
use oxabl_common::{FileId, VirtualSpan};
use oxabl_index::{
    BatchIndex, BranchKind, Completeness, ConditionalBranch, ConditionalInclude, DegradedReason,
    DependencyEdges, DirectIncludeInput, EdgeInputs, EdgeKind, EdgeTarget, IncludeOriginInput,
    NestedUnresolvedIncludeInput, UnreadableIncludeInput, UnresolvedIncludeInput, build_edge_set,
};
use oxabl_parser::Parser;
use oxabl_schema::test_support::{customer_schema, schema_from_df};
use oxabl_schema::{
    CANDIDATES_MAX, DatabaseFile, DatabaseFiles, DatabaseId, OPERANDS_MAX, Schema, SchemaLoader,
};
use oxabl_semantic::{AnalysisContext, NullIndex, Semantic, UnresolvedReason, analyze_file};
use oxabl_workspace::InMemoryFileSystem;

const ANALYSED: FileId = FileId::new(1);

/// A parent class with one method, and where a `/src` include-path entry makes the
/// index look for it: a qualified name maps onto a relative path.
const CALC_BASE: &str = "CLASS orders.calc-base:\n\
                         METHOD PUBLIC INTEGER calc-total():\n\
                         RETURN 0.\n\
                         END METHOD.\n\
                         END CLASS.";
const CALC_BASE_PATH: &str = "/src/orders/calc-base.cls";

/// The child *calls* the inherited method, which is what makes the supertype chain
/// walk run and record a class lookup. A header that names a parent nobody uses
/// asks the index nothing.
const CHILD: &str = "CLASS orders.child INHERITS orders.calc-base:\n\
                     METHOD PUBLIC VOID run-it():\n\
                     DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n\
                     v-total = calc-total().\n\
                     MESSAGE v-total.\n\
                     END METHOD.\n\
                     END CLASS.";

/// The same child, plus a schema buffer, so one file produces edges of three kinds.
const CHILD_WITH_BUFFER: &str = "CLASS orders.child INHERITS orders.calc-base:\n\
                                 METHOD PUBLIC VOID run-it():\n\
                                 DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n\
                                 DEFINE BUFFER b FOR Customer.\n\
                                 FIND FIRST b NO-LOCK.\n\
                                 v-total = calc-total().\n\
                                 MESSAGE v-total.\n\
                                 END METHOD.\n\
                                 END CLASS.";

/// Analyse `source` against `schema` and `index`, with no preprocessing — so the
/// model's spans are already the file's own bytes and the identity resolver below
/// is the truthful mapping.
fn analyse(source: &str, schema: &Schema, index: &dyn oxabl_semantic::WorkspaceIndex) -> Semantic {
    let tokens = oxabl_lexer::tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    let mut ctx = AnalysisContext::new(ANALYSED, source, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_index(index);
    ctx.schema_loaded = !schema.is_empty();
    analyze_file(program.statements, &ctx)
}

/// The mapping for an unpreprocessed buffer: virtual offsets *are* real offsets.
fn identity(span: VirtualSpan) -> Option<Span> {
    Some(Span {
        start: span.start,
        end: span.end,
    })
}

/// The include-site mapping for an unpreprocessed buffer: nothing came from an
/// include.
fn no_include(_span: VirtualSpan) -> Option<Span> {
    None
}

/// The unmodelled-site mapping for an unpreprocessed buffer: no file is named.
fn no_unmodelled_site(_span: VirtualSpan) -> Option<(PathBuf, u32, u32)> {
    None
}

fn inputs<'a>(
    semantic: &'a Semantic,
    schema: &'a Schema,
    direct: &'a [DirectIncludeInput<'a>],
    transitive: &'a [PathBuf],
    unresolved_includes: &'a [UnresolvedIncludeInput<'a>],
) -> EdgeInputs<'a> {
    EdgeInputs {
        semantic,
        schema,
        direct_includes: direct,
        transitive_includes: transitive,
        include_origins: &[],
        unresolved_includes,
        nested_unresolved_includes: &[],
        unreadable_includes: &[],
        parse_recovered: false,
        preprocessor_loss: false,
        resolve_span: &identity,
        include_site: &no_include,
        resolve_unmodelled_site: &no_unmodelled_site,
    }
}

fn nested(name: &str, include_site: Option<Span>) -> NestedUnresolvedIncludeInput<'_> {
    NestedUnresolvedIncludeInput {
        name,
        include_site,
        unknowable: false,
    }
}

fn dirs(entries: &[&str]) -> Vec<PathBuf> {
    entries.iter().map(PathBuf::from).collect()
}

/// `target` as the tests spell paths: forward slashes on every platform.
fn target_key(target: &EdgeTarget) -> String {
    target.key().replace('\\', "/")
}

fn targets(kind: EdgeKind, edges: &oxabl_index::DependencyEdges) -> Vec<String> {
    edges.of_kind(kind).map(|e| target_key(&e.target)).collect()
}

// One file is one dependency however the resolver spelled it. `Path` equality
// compares components, so it already sees through a `.`; it keeps a `..` as a real
// component, so `/proj/sub/../shared.i` and `/proj/shared.i` compared unequal and
// the same include was emitted as direct *and* transitive — doubling its weight in
// an impact answer.
#[test]
fn one_include_spelled_two_ways_is_one_edge() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let direct = [DirectIncludeInput {
        path: Path::new("/proj/shared.i"),
        site: Span { start: 0, end: 9 },
    }];
    let transitive = dirs(&["/proj/sub/../shared.i"]);
    let edges = build_edge_set(&inputs(&semantic, &schema, &direct, &transitive, &[]));

    assert_eq!(
        targets(EdgeKind::DirectInclude, &edges),
        vec!["/proj/shared.i"]
    );
    assert!(
        targets(EdgeKind::TransitiveInclude, &edges).is_empty(),
        "the same file must not also be transitive, got {:?}",
        targets(EdgeKind::TransitiveInclude, &edges)
    );
}

// And the emitted target carries the normalised spelling, so a consumer keying on
// it agrees with the reverse query by construction.
#[test]
fn an_include_target_is_emitted_normalised() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let direct = [DirectIncludeInput {
        path: Path::new("/proj/sub/../shared.i"),
        site: Span { start: 0, end: 9 },
    }];
    let edges = build_edge_set(&inputs(&semantic, &schema, &direct, &[], &[]));

    assert_eq!(
        targets(EdgeKind::DirectInclude, &edges),
        vec!["/proj/shared.i"]
    );
}

#[test]
fn direct_and_transitive_includes_are_not_confused() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let direct = [DirectIncludeInput {
        path: Path::new("/proj/outer.i"),
        site: Span { start: 0, end: 9 },
    }];
    // The transitive list is everything the expansion read, the direct include
    // among them — so the builder must not report `outer.i` twice.
    let transitive = dirs(&["/proj/outer.i", "/proj/inner.i"]);
    let edges = build_edge_set(&inputs(&semantic, &schema, &direct, &transitive, &[]));

    assert_eq!(
        targets(EdgeKind::DirectInclude, &edges),
        vec!["/proj/outer.i"]
    );
    assert_eq!(
        targets(EdgeKind::TransitiveInclude, &edges),
        vec!["/proj/inner.i"]
    );
    assert_eq!(
        edges.of_kind(EdgeKind::DirectInclude).next().unwrap().span,
        Some(Span { start: 0, end: 9 }),
        "a direct include carries the site of its own reference"
    );
    assert_eq!(
        edges
            .of_kind(EdgeKind::TransitiveInclude)
            .next()
            .unwrap()
            .span,
        None,
        "a transitive include is named in another file, so this one has no site"
    );
}

#[test]
fn a_transitive_include_carries_the_site_of_the_chain_that_reached_it() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let site = Span { start: 0, end: 9 };
    let direct = [DirectIncludeInput {
        path: Path::new("/proj/outer.i"),
        site,
    }];
    let transitive = dirs(&["/proj/outer.i", "/proj/inner.i", "/proj/orphan.i"]);
    let origins = [
        IncludeOriginInput {
            path: Path::new("/proj/outer.i"),
            site,
        },
        IncludeOriginInput {
            path: Path::new("/proj/inner.i"),
            site,
        },
    ];
    let edges = build_edge_set(&EdgeInputs {
        include_origins: &origins,
        ..inputs(&semantic, &schema, &direct, &transitive, &[])
    });

    let sites: Vec<_> = edges
        .of_kind(EdgeKind::TransitiveInclude)
        .map(|edge| (target_key(&edge.target), edge.span, edge.include_site))
        .collect();
    assert_eq!(
        sites,
        [
            ("/proj/inner.i".to_string(), None, Some(site)),
            ("/proj/orphan.i".to_string(), None, None),
        ]
    );
}

#[test]
fn a_resolved_class_reference_becomes_an_edge_carrying_its_span() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from(CALC_BASE_PATH), CALC_BASE);
    let paths = dirs(&["/src"]);
    let index = BatchIndex::new(&fs, &paths);
    let schema = Schema::empty();

    // The header names the class, and the body's inherited call walks to it as
    // well; both reach one edge.
    let source = CHILD;
    let semantic = analyse(source, &schema, &index);
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));

    let class_edges: Vec<_> = edges.of_kind(EdgeKind::ClassReference).collect();
    assert_eq!(class_edges.len(), 1, "got {class_edges:?}");
    assert_eq!(class_edges[0].target.key(), "orders.calc-base");
    assert!(
        matches!(class_edges[0].target, EdgeTarget::IndexedFile { .. }),
        "a resolved class names the file the index reached"
    );
    let span = class_edges[0]
        .span
        .expect("the header writes the name here");
    assert_eq!(
        &source[span.start as usize..span.end as usize],
        "orders.calc-base"
    );
}

/// A class named in a header, with a body large enough that a scan and a map
/// could plausibly differ, reports the header's span: the earliest place the
/// file names it.
#[test]
fn a_class_name_span_is_unchanged_by_the_per_file_map() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from(CALC_BASE_PATH), CALC_BASE);
    let paths = dirs(&["/src"]);
    let index = BatchIndex::new(&fs, &paths);
    let schema = Schema::empty();

    // Many symbols ahead of and behind the reference, so a scan that stopped early
    // and a map that recorded the wrong entry would disagree.
    let mut source = String::from("CLASS orders.child INHERITS orders.calc-base:\n");
    source.push_str("METHOD PUBLIC VOID run-it():\n");
    for index in 0..40 {
        source.push_str(&format!(
            "DEFINE VARIABLE v-pad{index} AS INTEGER NO-UNDO.\n"
        ));
    }
    source.push_str("DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n");
    source.push_str("v-total = calc-total().\n");
    source.push_str("MESSAGE v-total.\n");
    source.push_str("END METHOD.\nEND CLASS.");

    let semantic = analyse(&source, &schema, &index);
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));

    let class_edges: Vec<_> = edges.of_kind(EdgeKind::ClassReference).collect();
    assert_eq!(class_edges.len(), 1, "got {class_edges:?}");
    let span = class_edges[0].span.expect("the header writes the name");
    assert_eq!(
        &source[span.start as usize..span.end as usize],
        "orders.calc-base",
        "the span must still point at the name the header writes"
    );
}

/// A file with no class lookup pays nothing for the map, because there is nothing to
/// look up — the map is built on the first lookup rather than up front.
///
/// Asserted through the edge set rather than through a counter: a file that produces
/// no class edges and no unresolved class rows never entered the branch that builds
/// the map, and there is no other way to reach it.
#[test]
fn a_file_with_no_class_lookups_builds_no_map() {
    let schema = customer_schema();
    let semantic = analyse(
        "DEFINE BUFFER b FOR Customer.\nFIND FIRST b NO-LOCK.\n",
        &schema,
        &NullIndex,
    );
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));

    assert_eq!(edges.of_kind(EdgeKind::ClassReference).count(), 0);
    assert!(
        edges
            .unresolved()
            .iter()
            .all(|row| row.kind != EdgeKind::ClassReference),
        "a file that names no class must ask the index nothing"
    );
    assert_eq!(targets(EdgeKind::SchemaTable, &edges), vec!["customer"]);
}

#[test]
fn a_schema_edge_is_keyed_by_folded_table_name_and_case_collapses() {
    let schema = customer_schema();
    // Two buffers over the same table, spelled differently. Both carry a
    // `table_id`, and both must land on one edge.
    let semantic = analyse(
        "DEFINE BUFFER b-one FOR Customer.\n\
         DEFINE BUFFER b-two FOR CUSTOMER.\n\
         FIND FIRST b-one NO-LOCK.\n\
         FIND FIRST b-two NO-LOCK.\n",
        &schema,
        &NullIndex,
    );
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));

    let table_edges = targets(EdgeKind::SchemaTable, &edges);
    assert_eq!(
        table_edges,
        vec!["customer"],
        "one folded table name, however the source spelled it"
    );
}

#[test]
fn an_unresolved_reference_is_its_own_row_and_no_resolved_edge() {
    // A class on the paths that no file supplies: the index looked and answered
    // absent, which is a fact about the workspace rather than a missing capability.
    let fs = InMemoryFileSystem::new();
    let paths = dirs(&["/src"]);
    let index = BatchIndex::new(&fs, &paths);
    let schema = Schema::empty();

    let semantic = analyse(CHILD, &schema, &index);
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));

    assert_eq!(
        edges.of_kind(EdgeKind::ClassReference).count(),
        0,
        "an absent class must not appear as a resolved edge"
    );
    let rows = edges.unresolved();
    assert_eq!(rows.len(), 1, "got {rows:?}");
    assert_eq!(rows[0].kind, EdgeKind::ClassReference);
    assert_eq!(rows[0].name, "orders.calc-base");
    assert_eq!(rows[0].reason, UnresolvedReason::AbsentFromWorkspace);
}

/// The class names a source leaves unresolved, as a workspace with no classes
/// answers for it.
fn unresolved_class_names(source: &str) -> Vec<String> {
    let fs = InMemoryFileSystem::new();
    let paths = dirs(&["/src"]);
    let index = BatchIndex::new(&fs, &paths);
    let schema = Schema::empty();
    let semantic = analyse(source, &schema, &index);
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));
    assert_eq!(edges.of_kind(EdgeKind::ClassReference).count(), 0);
    edges
        .unresolved()
        .iter()
        .filter(|row| row.kind == EdgeKind::ClassReference)
        .map(|row| row.name.clone())
        .collect()
}

#[test]
fn a_short_data_type_spelling_is_no_class_reference() {
    let source = "DEFINE VARIABLE a AS i NO-UNDO.\n\
                  DEFINE VARIABLE b AS c NO-UNDO.\n\
                  DEFINE VARIABLE e AS l NO-UNDO.\n\
                  DEFINE VARIABLE f AS de NO-UNDO.\n\
                  DEFINE VARIABLE g AS da NO-UNDO.\n\
                  FUNCTION fn1 RETURNS i (INPUT p AS m):\n\
                  RETURN 0.\n\
                  END FUNCTION.\n";
    assert_eq!(unresolved_class_names(source), Vec::<String>::new());
}

#[test]
fn a_spelling_the_compiler_rejects_is_still_a_class_reference() {
    let source = "DEFINE VARIABLE a AS d NO-UNDO.\n\
                  DEFINE VARIABLE b AS ro NO-UNDO.\n";
    assert_eq!(unresolved_class_names(source), ["d", "ro"]);
}

#[test]
fn an_unresolvable_include_is_its_own_row_with_a_reason() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let unresolved_includes = [UnresolvedIncludeInput {
        name: "nowhere.i",
        site: Span { start: 0, end: 11 },
        unterminated: false,
        computed: false,
    }];
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &unresolved_includes));

    assert!(edges.edges().is_empty());
    let rows = edges.unresolved();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].kind, EdgeKind::DirectInclude);
    assert_eq!(rows[0].name, "nowhere.i");
    assert_eq!(rows[0].reason, UnresolvedReason::AbsentFromWorkspace);
    assert_eq!(rows[0].span, Some(Span { start: 0, end: 11 }));
}

#[test]
fn every_span_an_edge_carries_falls_inside_the_dependent_file() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from(CALC_BASE_PATH), CALC_BASE);
    let paths = dirs(&["/src"]);
    let index = BatchIndex::new(&fs, &paths);
    let schema = customer_schema();

    let source = CHILD_WITH_BUFFER;
    let semantic = analyse(source, &schema, &index);
    let direct = [DirectIncludeInput {
        path: Path::new("/proj/a.i"),
        site: Span { start: 0, end: 5 },
    }];
    let edges = build_edge_set(&inputs(&semantic, &schema, &direct, &[], &[]));

    assert!(!edges.edges().is_empty(), "the fixture must produce edges");
    for edge in edges.edges() {
        if let Some(span) = edge.span {
            assert!(
                span.start <= span.end && (span.end as usize) <= source.len(),
                "{edge:?} names bytes outside the dependent file"
            );
        }
    }
}

#[test]
fn two_edge_sets_from_identical_input_compare_equal() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from(CALC_BASE_PATH), CALC_BASE);
    let paths = dirs(&["/src"]);
    let schema = customer_schema();
    let source = CHILD_WITH_BUFFER;
    let direct = [DirectIncludeInput {
        path: Path::new("/proj/a.i"),
        site: Span { start: 0, end: 5 },
    }];
    let transitive = dirs(&["/proj/a.i", "/proj/b.i"]);

    let build = || {
        let index = BatchIndex::new(&fs, &paths);
        let semantic = analyse(source, &schema, &index);
        build_edge_set(&inputs(&semantic, &schema, &direct, &transitive, &[]))
    };
    assert_eq!(build(), build());
}

#[test]
fn an_edge_set_built_from_nothing_is_complete() {
    assert_eq!(
        DependencyEdges::default().completeness(),
        &Completeness::Complete
    );
    assert!(
        DependencyEdges::default()
            .completeness()
            .reasons()
            .is_empty()
    );

    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));
    assert!(edges.completeness().is_complete());
}

#[test]
fn unmodelled_sites_are_sorted_deduplicated_and_capped() {
    let schema = Schema::empty();
    let source = "UNDERLINE orders.nothere:two().\n".repeat(12);
    let fs = InMemoryFileSystem::new();
    let paths = dirs(&["/proj"]);
    let index = BatchIndex::new(&fs, &paths);
    let semantic = analyse(&source, &schema, &index);
    let resolve = |span: VirtualSpan| Some((PathBuf::from("/proj/main.p"), span.start + 1, 1u32));
    let edges = build_edge_set(&EdgeInputs {
        resolve_unmodelled_site: &resolve,
        ..inputs(&semantic, &schema, &[], &[], &[])
    });

    assert_eq!(
        edges.completeness().reasons(),
        [DegradedReason::UnmodelledStatement]
    );
    let sites = edges.unmodelled_sites();
    assert_eq!(sites.len(), oxabl_index::MAX_UNMODELLED_SITES, "{sites:?}");
    let lines: Vec<u32> = sites.iter().map(|site| site.line).collect();
    let mut sorted = lines.clone();
    sorted.sort_unstable();
    assert_eq!(lines, sorted);

    let same = |_: VirtualSpan| Some((PathBuf::from("/proj/main.p"), 1, 1));
    let deduplicated = build_edge_set(&EdgeInputs {
        resolve_unmodelled_site: &same,
        ..inputs(&semantic, &schema, &[], &[], &[])
    });
    assert_eq!(deduplicated.unmodelled_sites().len(), 1);
}

#[test]
fn each_way_of_losing_source_degrades_the_set_for_its_own_reason() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let reasons = |inputs: EdgeInputs<'_>| build_edge_set(&inputs).completeness().clone();

    let base = || inputs(&semantic, &schema, &[], &[], &[]);
    assert_eq!(
        reasons(EdgeInputs {
            parse_recovered: true,
            ..base()
        }),
        Completeness::Degraded {
            reasons: vec![DegradedReason::ParseRecovered]
        }
    );
    assert_eq!(
        reasons(EdgeInputs {
            nested_unresolved_includes: &[nested("deep.i", None)],
            ..base()
        }),
        Completeness::Degraded {
            reasons: vec![DegradedReason::UnresolvedInclude]
        }
    );
    assert_eq!(
        reasons(EdgeInputs {
            unreadable_includes: &[UnreadableIncludeInput {
                name: "latin.i",
                path: Path::new("/src/latin.i"),
                site: None,
                include_site: None,
            }],
            ..base()
        }),
        Completeness::Degraded {
            reasons: vec![DegradedReason::UnreadableInclude]
        }
    );
}

#[test]
fn reasons_are_sorted_and_not_repeated() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let unresolved = [UnresolvedIncludeInput {
        name: "a.i",
        site: Span { start: 0, end: 5 },
        unterminated: false,
        computed: false,
    }];
    let edges = build_edge_set(&EdgeInputs {
        parse_recovered: true,
        nested_unresolved_includes: &[nested("b.i", None)],
        ..inputs(&semantic, &schema, &[], &[], &unresolved)
    });
    assert_eq!(
        edges.completeness().reasons(),
        [
            DegradedReason::ParseRecovered,
            DegradedReason::UnresolvedInclude
        ]
    );
}

#[test]
fn a_nested_unresolved_include_is_a_transitive_row_with_no_site() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let edges = build_edge_set(&EdgeInputs {
        nested_unresolved_includes: &[nested("deep.i", None), nested("deep.i", None)],
        ..inputs(&semantic, &schema, &[], &[], &[])
    });

    let rows = edges.unresolved();
    assert_eq!(rows.len(), 1, "one name reached twice is one row: {rows:?}");
    assert_eq!(rows[0].kind, EdgeKind::TransitiveInclude);
    assert_eq!(rows[0].name, "deep.i");
    assert_eq!(rows[0].reason, UnresolvedReason::AbsentFromWorkspace);
    assert_eq!(rows[0].span, None);
}

#[test]
fn an_unreadable_include_keeps_its_edge_and_adds_a_row() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let site = Span { start: 0, end: 9 };
    let edges = build_edge_set(&EdgeInputs {
        unreadable_includes: &[
            UnreadableIncludeInput {
                name: "latin.i",
                path: Path::new("/src/latin.i"),
                site: Some(site),
                include_site: None,
            },
            UnreadableIncludeInput {
                name: "deep.i",
                path: Path::new("/src/deep.i"),
                site: None,
                include_site: None,
            },
        ],
        ..inputs(&semantic, &schema, &[], &[], &[])
    });

    assert_eq!(targets(EdgeKind::DirectInclude, &edges), ["/src/latin.i"]);
    assert_eq!(
        targets(EdgeKind::TransitiveInclude, &edges),
        ["/src/deep.i"]
    );
    let rows = edges.unresolved();
    assert_eq!(rows.len(), 2, "got {rows:?}");
    assert!(
        rows.iter()
            .all(|row| row.reason == UnresolvedReason::PresentButUnusable)
    );
    assert!(
        rows.iter()
            .any(|row| row.kind == EdgeKind::DirectInclude && row.span == Some(site))
    );
}

#[test]
fn an_unterminated_include_is_unknowable_not_absent() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let unresolved = [UnresolvedIncludeInput {
        name: "a.i",
        site: Span { start: 0, end: 1 },
        unterminated: true,
        computed: false,
    }];
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &unresolved));

    let rows = edges.unresolved();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].kind, EdgeKind::DirectInclude);
    assert_eq!(rows[0].reason, UnresolvedReason::Unknowable);
    assert_eq!(
        edges.completeness().reasons(),
        [DegradedReason::UnresolvedInclude]
    );
}

#[test]
fn a_nested_row_carries_the_site_of_the_chain_that_reached_it() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let chain = Span { start: 4, end: 12 };
    let edges = build_edge_set(&EdgeInputs {
        nested_unresolved_includes: &[nested("deep.i", Some(chain))],
        unreadable_includes: &[UnreadableIncludeInput {
            name: "latin.i",
            path: Path::new("/src/latin.i"),
            site: None,
            include_site: Some(chain),
        }],
        ..inputs(&semantic, &schema, &[], &[], &[])
    });

    let rows = edges.unresolved();
    assert_eq!(rows.len(), 2, "got {rows:?}");
    assert!(rows.iter().all(|row| row.include_site == Some(chain)));
    assert!(
        edges
            .edges()
            .iter()
            .all(|edge| edge.include_site == Some(chain)),
        "the unreadable file's edge names the chain too"
    );
}

#[test]
fn a_preprocessor_loss_degrades_the_set_for_its_own_reason() {
    let schema = Schema::empty();
    let semantic = analyse("MESSAGE \"hi\".", &schema, &NullIndex);
    let edges = build_edge_set(&EdgeInputs {
        preprocessor_loss: true,
        ..inputs(&semantic, &schema, &[], &[], &[])
    });

    assert_eq!(
        edges.completeness().reasons(),
        [DegradedReason::PreprocessorLoss]
    );
}

/// Every `RUN` target shape the parser takes whole, with the file that satisfies it.
const RUN_SHAPES: &[(&str, &str)] = &[
    ("a/b.c.p", "/src/a/b.c.p"),
    ("util\\export.p", "/src/util/export.p"),
    ("3rd/x.p", "/src/3rd/x.p"),
    ("./sub2.p", "/src/sub2.p"),
    ("a.b/c.p", "/src/a.b/c.p"),
];

#[test]
fn every_run_target_shape_becomes_a_program_edge_naming_the_whole_target() {
    for &(target, path) in RUN_SHAPES {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from(path), "MESSAGE \"x\".");
        let paths = dirs(&["/src"]);
        let index = BatchIndex::new(&fs, &paths);
        let schema = Schema::empty();

        let source = format!("RUN {target}.\n");
        let semantic = analyse(&source, &schema, &index);
        let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));

        let program: Vec<_> = edges.of_kind(EdgeKind::ProgramReference).collect();
        assert_eq!(program.len(), 1, "{target}: {program:?}");
        assert_eq!(program[0].target.key(), target.to_lowercase(), "{target}");
        assert!(
            matches!(program[0].target, EdgeTarget::IndexedFile { .. }),
            "{target}: a resolved target names the file the index reached"
        );
        let span = program[0].span.expect("the RUN writes the name here");
        assert_eq!(
            &source[span.start as usize..span.end as usize],
            target,
            "{target}"
        );
        assert!(edges.unresolved().is_empty(), "{target}");
    }
}

#[test]
fn an_absent_run_target_row_keeps_the_whole_written_name() {
    for &(target, _) in RUN_SHAPES {
        let fs = InMemoryFileSystem::new();
        let paths = dirs(&["/src"]);
        let index = BatchIndex::new(&fs, &paths);
        let schema = Schema::empty();

        let source = format!("RUN {target}.\n");
        let semantic = analyse(&source, &schema, &index);
        let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));

        assert_eq!(edges.of_kind(EdgeKind::ProgramReference).count(), 0);
        let rows = edges.unresolved();
        assert_eq!(rows.len(), 1, "{target}: {rows:?}");
        assert_eq!(rows[0].kind, EdgeKind::ProgramReference);
        assert_eq!(rows[0].name, target.to_lowercase(), "{target}");
        assert_eq!(rows[0].reason, UnresolvedReason::AbsentFromWorkspace);
    }
}

fn conditional(name: &str, at: Option<u32>) -> ConditionalInclude {
    ConditionalInclude {
        name: name.to_string(),
        span: at.map(|start| Span {
            start,
            end: start + 5,
        }),
        include_site: None,
        branches: vec![ConditionalBranch {
            kind: BranchKind::If,
            condition: "FALSE".to_string(),
        }],
        computed_name: false,
        decided: false,
    }
}

#[test]
fn conditional_includes_are_never_edges_and_come_back_ordered_and_once() {
    let edges = DependencyEdges::default().with_conditional_includes(vec![
        conditional("b.i", Some(20)),
        conditional("a.i", Some(10)),
        conditional("b.i", Some(20)),
        conditional("c.i", None),
    ]);

    let got: Vec<_> = edges
        .conditional_includes()
        .iter()
        .map(|c| c.name.as_str())
        .collect();
    assert_eq!(got, ["a.i", "b.i", "c.i"]);
    assert!(edges.edges().is_empty());
    assert!(edges.unresolved().is_empty());
    assert!(edges.is_empty());
    assert!(edges.completeness().is_complete());
}

#[test]
fn a_set_without_conditional_includes_compares_equal_to_the_default() {
    assert!(DependencyEdges::default().conditional_includes().is_empty());
    assert_eq!(
        DependencyEdges::default().with_conditional_includes(Vec::new()),
        DependencyEdges::default()
    );
}

/// The schema-table edges of `source`, analysed against the `Customer` schema.
fn table_edges(source: &str) -> Vec<String> {
    let schema = customer_schema();
    let semantic = analyse(source, &schema, &NullIndex);
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));
    targets(EdgeKind::SchemaTable, &edges)
}

#[test]
fn a_table_named_only_as_a_record_is_an_edge() {
    for source in [
        "FIND FIRST Customer NO-LOCK.",
        "FIND LAST Customer.",
        "FIND NEXT Customer.",
        "FIND PREV Customer.",
        "FIND CURRENT Customer.",
        "FIND Customer 1.",
        "FIND sports.Customer 1.",
        "FIND FIRST Customer USE-INDEX k NO-LOCK NO-ERROR.",
        "FIND FIRST ttOrder OF Customer.",
        "CREATE Customer.",
        "DELETE Customer.",
        "RELEASE Customer.",
        "VALIDATE Customer.",
        "BUFFER-COPY Customer TO Customer.",
        "BUFFER-COMPARE Customer TO Customer.",
        "DEFINE QUERY q FOR Customer.",
        "OPEN QUERY q FOR EACH Customer.",
        "OPEN QUERY q PRESELECT EACH Customer.",
        "FOR EACH ttOrder OF Customer: END.",
        "FOR EACH ttOrder NO-LOCK, EACH Customer NO-LOCK: END.",
        "FOR EACH ttOrder, FIRST Customer WHERE Customer.CustNum = 1: END.",
        "DO FOR Customer: END.",
        "REPEAT PRESELECT EACH Customer: END.",
        "MESSAGE CAN-FIND(ttOrder OF Customer).",
        "DEFINE TEMP-TABLE tt NO-UNDO LIKE Customer.",
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD x LIKE Customer.Name.",
        "DEFINE WORK-TABLE wt LIKE Customer.",
        "DEFINE VARIABLE v LIKE Customer.Name NO-UNDO.",
        "DEFINE VARIABLE v LIKE sports.Customer.Name NO-UNDO.",
        "DEFINE INPUT PARAMETER p LIKE Customer.Name NO-UNDO.",
        "FUNCTION f RETURNS LOGICAL (BUFFER fb FOR Customer): RETURN TRUE. END FUNCTION.",
        "FUNCTION f RETURNS LOGICAL (BUFFER fb FOR Customer) FORWARD.",
        "FUNCTION f RETURNS LOGICAL (INPUT p LIKE Customer.Name) FORWARD.",
        "UPDATE Customer.",
        "SET Customer.",
        "PROMPT-FOR Customer.",
        "INSERT Customer.",
        "IMPORT Customer.",
        "EXPORT Customer.",
        "ENABLE Customer WITH FRAME f.",
        "PUT Customer.Name.",
        "DISABLE TRIGGERS FOR LOAD OF Customer.",
        "ON WRITE OF Customer DO: END.",
        "ON ASSIGN OF Customer.Name DO: END.",
        "TRIGGER PROCEDURE FOR WRITE OF Customer.",
        "TRIGGER PROCEDURE FOR ASSIGN OF Customer.Name.",
        "DEFINE FRAME f Customer.Name.",
        "DEFINE QUERY q FOR Customer. DEFINE BROWSE br QUERY q DISPLAY Customer.Name WITH 5 DOWN.",
        "DEFINE DATA-SOURCE ds FOR Customer.",
    ] {
        assert_eq!(table_edges(source), ["customer"], "{source}");
    }
}

#[test]
fn a_local_name_or_a_bare_field_names_no_table() {
    for source in [
        "DEFINE TEMP-TABLE Customer NO-UNDO FIELD x AS INTEGER. FIND FIRST Customer.",
        "DEFINE VARIABLE Customer AS INTEGER NO-UNDO. UPDATE Customer.",
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS CHARACTER. DEFINE VARIABLE v LIKE tt.f NO-UNDO.",
        "DEFINE VARIABLE v LIKE Name NO-UNDO.",
        "FIND FIRST ttOrder NO-LOCK.",
        "DO TRANSACTION: END.",
    ] {
        assert!(table_edges(source).is_empty(), "{source}");
    }
}

#[test]
fn a_dynamic_buffer_field_named_like_a_table_is_no_edge() {
    for source in [
        "DEFINE VARIABLE h AS HANDLE NO-UNDO. PUT h::Customer.",
        "DEFINE VARIABLE h AS HANDLE NO-UNDO. DEFINE TEMP-TABLE tt NO-UNDO FIELD x AS INTEGER. \
         FOR EACH tt, EACH ttOrder WHERE ttOrder.x = h::Customer: END.",
    ] {
        assert!(table_edges(source).is_empty(), "{source}");
    }
}

#[test]
fn a_table_named_by_raw_transfer_underline_or_current_changed_is_an_edge() {
    for source in [
        "RAW-TRANSFER Customer TO Customer.",
        "RAW-TRANSFER BUFFER Customer TO BUFFER Customer.",
        "UNDERLINE Customer.Name.",
        "UNDERLINE Customer.Name WITH FRAME f.",
        "MESSAGE CURRENT-CHANGED Customer.",
        "MESSAGE CURRENT-CHANGED(Customer).",
        "IF CURRENT-CHANGED Customer THEN MESSAGE 1.",
    ] {
        assert_eq!(table_edges(source), ["customer"], "{source}");
    }
}

#[test]
fn a_table_inside_a_format_option_expression_is_an_edge() {
    let mut missing = Vec::new();
    for source in [
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         UPDATE v VALIDATE(CAN-FIND(Customer WHERE Customer.CustNum = v), \"bad\") WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         SET v VALIDATE(CAN-FIND(Customer WHERE Customer.CustNum = v), \"bad\") WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         FORM v VALIDATE(CAN-FIND(Customer WHERE Customer.CustNum = v), \"bad\") WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         PROMPT-FOR v VALIDATE(CAN-FIND(Customer WHERE Customer.CustNum = v), \"bad\") WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         ENABLE v VALIDATE(CAN-FIND(Customer WHERE Customer.CustNum = v), \"bad\") WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         UPDATE v WHEN CAN-FIND(Customer WHERE Customer.CustNum = v) WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         SET v WHEN CAN-FIND(Customer WHERE Customer.CustNum = v) WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         FORM v WHEN CAN-FIND(Customer WHERE Customer.CustNum = v) WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         DISPLAY v VALIDATE(CAN-FIND(Customer WHERE Customer.CustNum = v), \"bad\") WITH FRAME f.",
        "DEFINE VARIABLE v AS INTEGER NO-UNDO. \
         DEFINE FRAME f v VALIDATE(CAN-FIND(Customer WHERE Customer.CustNum = v), \"bad\").",
    ] {
        if table_edges(source) != ["customer"] {
            missing.push(source);
        }
    }
    assert!(missing.is_empty(), "no table edge for: {missing:#?}");
}

const SEQUENCES_DF: &str = "ADD SEQUENCE \"Cust-Seq\"\n  INITIAL 1\n  INCREMENT 1\n\n\
                            ADD SEQUENCE \"Order-Seq\"\n  INITIAL 1\n  INCREMENT 1\n";

/// The schema-sequence edges of `source`, analysed against two sequences.
fn sequence_edges(source: &str) -> Vec<String> {
    let schema = schema_from_df(SEQUENCES_DF);
    let semantic = analyse(source, &schema, &NullIndex);
    let edges = build_edge_set(&inputs(&semantic, &schema, &[], &[], &[]));
    targets(EdgeKind::SchemaSequence, &edges)
}

#[test]
fn a_sequence_read_is_an_edge_keyed_by_folded_name() {
    let both = "DEFINE VARIABLE i AS INT64 NO-UNDO.\n\
                i = NEXT-VALUE(Cust-Seq).\n\
                i = CURRENT-VALUE(CUST-SEQ).\n\
                i = NEXT-VALUE(order-seq).\n";
    assert_eq!(sequence_edges(both), vec!["cust-seq", "order-seq"]);
    // A sequence the schema lacks has no edge, and a file that reads none has none.
    assert!(
        sequence_edges("DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = NEXT-VALUE(nope).\n").is_empty()
    );
    assert!(sequence_edges("MESSAGE \"x\".\n").is_empty());
}

#[test]
fn a_dynamic_sequence_call_is_an_edge_to_every_sequence() {
    for call in [
        "DYNAMIC-NEXT-VALUE(name, \"db\")",
        "DYNAMIC-CURRENT-VALUE(name)",
    ] {
        let source = format!(
            "DEFINE VARIABLE name AS CHARACTER NO-UNDO.\nDEFINE VARIABLE i AS INT64 NO-UNDO.\ni = {call}.\n"
        );
        assert_eq!(sequence_edges(&source), vec!["*"], "{call}");
    }
}

#[test]
fn a_dynamic_call_with_a_literal_name_is_an_edge_to_that_sequence_only() {
    // The literal names one sequence of the schema: no other sequence can be read.
    let literal = "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = DYNAMIC-NEXT-VALUE(\"Cust-Seq\").\n";
    assert_eq!(sequence_edges(literal), vec!["cust-seq"]);
    let current =
        "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = DYNAMIC-CURRENT-VALUE(\"Order-Seq\", \"db\").\n";
    assert_eq!(sequence_edges(current), vec!["order-seq"]);
    // Control: a computed operand, in the same file as a literal one, still can
    // read any sequence.
    let both = "DEFINE VARIABLE name AS CHARACTER NO-UNDO.\nDEFINE VARIABLE i AS INT64 NO-UNDO.\n\
                i = DYNAMIC-NEXT-VALUE(\"Cust-Seq\").\ni = DYNAMIC-NEXT-VALUE(name).\n";
    assert_eq!(sequence_edges(both), vec!["*", "cust-seq"]);
    // An operand that is no plain string literal is computed.
    let joined =
        "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = DYNAMIC-NEXT-VALUE(\"Cust\" + \"-Seq\").\n";
    assert_eq!(sequence_edges(joined), vec!["*"]);
    // A literal names one sequence, also when the schema lacks it: no edge at all.
    let unknown = "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = DYNAMIC-NEXT-VALUE(\"Nope-Seq\").\n";
    assert!(sequence_edges(unknown).is_empty());
}

#[test]
fn a_plain_sequence_call_is_no_edge_to_every_sequence() {
    let source = "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = NEXT-VALUE(Cust-Seq).\ni = CURRENT-VALUE(Order-Seq).\n";
    assert!(!sequence_edges(source).contains(&"*".to_string()));
}

// ----- Two or more databases -----

fn table_df(name: &str, field: &str) -> String {
    format!("ADD TABLE \"{name}\"\n\nADD FIELD \"{field}\" OF \"{name}\" AS integer\n\n")
}

/// Each database with the text of its schema file.
fn databases(databases: &[(&str, String)], aliases: &[(&str, &str)]) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let files: Vec<DatabaseFiles> = databases
        .iter()
        .zip(1u32..)
        .map(|((name, text), id)| {
            let path = PathBuf::from(format!("/schema/{name}.df"));
            fs.insert(path.clone(), text.clone());
            DatabaseFiles {
                name: (*name).to_owned(),
                files: vec![DatabaseFile {
                    id: FileId::new(id),
                    path,
                }],
            }
        })
        .collect();
    let aliases: Vec<(String, DatabaseId)> = aliases
        .iter()
        .map(|(alias, database)| {
            let at = databases.iter().position(|(name, _)| name == database);
            let at = u8::try_from(at.unwrap()).unwrap();
            ((*alias).to_owned(), DatabaseId::new(at))
        })
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &aliases, &fs);
    assert_eq!(diagnostics, []);
    schema
}

/// `dba` and `dbb` both hold `acct` and the sequence `seqab`.
fn two_databases() -> Schema {
    let sequence = "ADD SEQUENCE \"seqab\"\n\n";
    let dba = table_df("acct", "ka")
        + &table_df("onlya", "x")
        + &table_df("customer", "name")
        + &table_df("cust", "c")
        + sequence;
    let dbb = table_df("acct", "kb") + &table_df("fab", "f") + sequence;
    databases(&[("dba", dba), ("dbb", dbb)], &[("app", "dbb")])
}

fn schema_edges_of(source: &str, schema: &Schema) -> DependencyEdges {
    let semantic = analyse(source, schema, &NullIndex);
    build_edge_set(&inputs(&semantic, schema, &[], &[], &[]))
}

/// The lookup keys and the tables of the edges of `source`.
fn keys_and_tables(source: &str, schema: &Schema) -> (Vec<String>, Vec<String>) {
    let edges = schema_edges_of(source, schema);
    (
        targets(EdgeKind::SchemaLookup, &edges),
        targets(EdgeKind::SchemaTable, &edges),
    )
}

#[track_caller]
fn assert_edges(source: &str, schema: &Schema, keys: &[&str], tables: &[&str]) {
    let (found_keys, found_tables) = keys_and_tables(source, schema);
    assert_eq!(found_keys, keys, "keys of {source}");
    assert_eq!(found_tables, tables, "tables of {source}");
}

#[test]
fn a_table_edge_names_the_database_of_the_table() {
    let schema = two_databases();
    assert_edges(
        "FIND FIRST dba.acct.",
        &schema,
        &["t:dba/acct"],
        &["dba.acct"],
    );
    assert_edges(
        "DEFINE BUFFER b FOR dbb.acct.",
        &schema,
        &["t:dbb/acct"],
        &["dbb.acct"],
    );
}

// A change of either table can change what the name means.
#[test]
fn a_name_with_two_answers_has_an_edge_to_each() {
    let schema = two_databases();
    assert_edges(
        "FIND FIRST acct.",
        &schema,
        &["t*:acct"],
        &["dba.acct", "dbb.acct"],
    );
    assert_edges(
        "FIND FIRST xx.acct.",
        &schema,
        &["t*:acct", "t:xx/acct"],
        &["dba.acct", "dbb.acct"],
    );
}

#[test]
fn a_field_position_keeps_the_qualifier_or_the_database_key() {
    let schema = two_databases();
    assert_edges(
        "DISPLAY customer.name.",
        &schema,
        &["q:customer", "t*:customer"],
        &["dba.customer"],
    );
    assert_edges("DISPLAY dbb.fa.", &schema, &["t:dbb/fa"], &["dbb.fab"]);
    // `dbb` is a database and a table of `dba` with the field `fa`, so both
    // readings have their key.
    let dba = table_df("dbb", "fa");
    let with_a_table_dbb = databases(&[("dba", dba), ("dbb", table_df("acct", "k"))], &[]);
    assert_edges(
        "DISPLAY dbb.fa.",
        &with_a_table_dbb,
        &["t*:dbb", "t:dbb/fa"],
        &["dba.dbb"],
    );
    assert_edges(
        "IF AVAILABLE dictdb.cust THEN MESSAGE 1.",
        &schema,
        &["t:dba/cust"],
        &["dba.cust"],
    );
    assert_edges("DISPLAY app.acct.", &schema, &["t:dbb/acct"], &["dbb.acct"]);
    assert_edges(
        "DISPLAY zz.acct.",
        &schema,
        &["t*:acct", "t:zz/acct"],
        &["dba.acct", "dbb.acct"],
    );
}

#[test]
fn a_name_past_the_candidate_cap_has_the_edge_to_any_table() {
    let many: String = (0..=CANDIDATES_MAX)
        .map(|n| table_df(&format!("acc{n:02}"), "k"))
        .collect();
    let schema = databases(&[("dba", many), ("dbb", table_df("onlyb", "y"))], &[]);
    assert_edges(
        "FIND FIRST xx.acc.",
        &schema,
        &["t*:acc", "t:xx/acc"],
        &["*"],
    );
}

/// [`assert_edges`] with keys that may stand beside others: the reader of a
/// statement that the AST does not model looks each of its names up.
#[track_caller]
fn assert_operand_edges(source: &str, schema: &Schema, keys: &[&str], tables: &[&str]) {
    let (found_keys, found_tables) = keys_and_tables(source, schema);
    for key in keys {
        assert!(
            found_keys.iter().any(|found| found == key),
            "{key} of {source}: {found_keys:?}"
        );
    }
    assert_eq!(found_tables, tables, "tables of {source}");
}

// Each of these names `dbb.acct` in a place that the AST holds as no record.
#[test]
fn a_table_operand_has_its_key_and_its_edge() {
    let schema = two_databases();
    assert_operand_edges(
        "DEFINE NEW SHARED QUERY q FOR dbb.acct.",
        &schema,
        &["t:dbb/acct"],
        &["dbb.acct"],
    );
    assert_operand_edges(
        "FOR EACH dba.onlya BY dbb.acct.kb:\nEND.",
        &schema,
        &["t:dba/onlya", "t:dbb/acct"],
        &["dba.onlya", "dbb.acct"],
    );
    assert_operand_edges(
        "PROCEDURE p:\n  REPEAT i = 1 TO EXTENT(dbb.acct.kb):\n    LEAVE.\n  END.\n\
         END PROCEDURE.",
        &schema,
        &["t:dbb/acct"],
        &["dbb.acct"],
    );
}

#[test]
fn an_of_operand_has_its_key_and_its_edge() {
    let dba = table_df("p", "c");
    let dbb = table_df("q", "c");
    let schema = databases(&[("dba", dba), ("dbb", dbb)], &[]);
    for then in [
        "MESSAGE 1.",
        "UPDATE v WITH FRAME f EDITING: READKEY. APPLY LASTKEY. END.",
    ] {
        let source = format!(
            "PROCEDURE pr:\n  IF CAN-FIND(FIRST dba.p OF dbb.q) THEN {then}\nEND PROCEDURE."
        );
        assert_operand_edges(
            &source,
            &schema,
            &["t:dba/p", "t:dbb/q"],
            &["dba.p", "dbb.q"],
        );
    }
}

#[test]
fn a_statement_past_the_operand_cap_has_the_edge_to_any_table() {
    let schema = two_databases();
    let source = |columns: usize| {
        let columns = "dba.onlya.x ".repeat(columns);
        format!("DISPLAY 1 WITH FRAME f {columns}dbb.acct.kb.")
    };
    let under = schema_edges_of(&source(1), &schema);
    assert_eq!(
        targets(EdgeKind::SchemaTable, &under),
        ["dba.onlya", "dbb.acct"]
    );
    assert!(under.completeness().is_complete());

    let past = schema_edges_of(&source(OPERANDS_MAX), &schema);
    assert_eq!(targets(EdgeKind::SchemaTable, &past), ["*", "dba.onlya"]);
    assert_eq!(
        past.completeness().reasons(),
        [DegradedReason::TooManyOperands]
    );
}

#[test]
fn a_sequence_edge_names_the_database_of_the_sequence() {
    let schema = two_databases();
    let edges = |source: &str| {
        let edges = schema_edges_of(source, &schema);
        (
            targets(EdgeKind::SchemaLookup, &edges),
            targets(EdgeKind::SchemaSequence, &edges),
        )
    };
    let (keys, sequences) = edges("MESSAGE NEXT-VALUE(seqab).");
    assert_eq!(keys, ["s*:seqab"]);
    assert_eq!(sequences, ["dba.seqab", "dbb.seqab"]);
    let (keys, sequences) = edges("MESSAGE NEXT-VALUE(seqab, dbb).");
    assert_eq!(keys, ["s:dbb/seqab"]);
    assert_eq!(sequences, ["dbb.seqab"]);
}

#[test]
fn a_run_time_literal_has_the_run_time_key() {
    let schema = two_databases();
    assert_edges(
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE BUFFER h FOR TABLE \"acct\".",
        &schema,
        &["tr:acct"],
        // The first database that holds the name, as the run-time takes it.
        &["dba.acct"],
    );
}

#[test]
fn one_database_has_no_lookup_edge() {
    let schema = customer_schema();
    let edges = schema_edges_of("FIND FIRST customer.\nDISPLAY zz.customer.", &schema);
    assert!(targets(EdgeKind::SchemaLookup, &edges).is_empty());
    assert_eq!(targets(EdgeKind::SchemaTable, &edges), ["customer"]);
}

// The statements of the compiler runs that name a table (MB04 to MB06). A
// form that records no key would hide the use from a schema change.
#[test]
fn each_statement_form_records_the_key_of_its_table() {
    let schema = two_databases();
    let forms = [
        "CREATE dba.acct.",
        "DEFINE QUERY q FOR dba.acct.",
        "OPEN QUERY q FOR EACH dba.acct.",
        "DELETE dba.acct.",
        "IF AVAILABLE dba.acct THEN MESSAGE 1.",
        "DEFINE TEMP-TABLE tt FIELD ka AS INTEGER.\nBUFFER-COPY tt TO dba.acct.",
        "RELEASE dba.acct.",
        "VALIDATE dba.acct.",
        "DEFINE VARIABLE r AS RAW NO-UNDO.\nRAW-TRANSFER r TO dba.acct.",
        "TRIGGER PROCEDURE FOR WRITE OF dba.acct.",
        "IF CAN-FIND(FIRST dba.acct) THEN MESSAGE 1.",
        "DEFINE NEW SHARED BUFFER x FOR dba.acct.",
        "DEFINE VARIABLE v LIKE dba.acct.ka.",
        "DEFINE TEMP-TABLE tt LIKE dba.acct.",
        "ON WRITE OF dba.acct DO:\nEND.",
        "DEFINE FRAME f dba.acct.ka.",
        "PROMPT-FOR dba.acct.ka.",
        "PROCEDURE pr:\nDEFINE PARAMETER BUFFER pb FOR dba.acct.\nEND PROCEDURE.",
        "DO FOR dba.acct:\nEND.",
        "FOR EACH dba.acct:\nEND.",
        "REPEAT FOR dba.acct:\nLEAVE.\nEND.",
    ];
    for source in forms {
        assert_operand_edges(source, &schema, &["t:dba/acct"], &["dba.acct"]);
    }
}

/// The databases of the compiler runs: `dba` and `dbb`, with the tables that a
/// run adds to one of them.
fn run_schema(added: &[(&str, &str, &[&str])]) -> Schema {
    let tables = |database: &str| -> String {
        let base: &[(&str, &[&str])] = match database {
            "dba" => &[
                ("acct", &["k", "ka"]),
                ("onlya", &["x"]),
                ("item", &["k"]),
                ("invoice", &["k"]),
                ("p", &["c"]),
                ("q", &["c"]),
            ],
            _ => &[
                ("acct", &["k", "kb"]),
                ("onlyb", &["y"]),
                ("itemx", &["k"]),
                ("invline", &["k"]),
                ("q", &["c"]),
            ],
        };
        let added = added.iter().filter(|(of, _, _)| *of == database);
        let added = added.map(|&(_, table, fields)| (table, fields));
        let text: String = base
            .iter()
            .copied()
            .chain(added)
            .flat_map(|(table, fields)| fields.iter().map(move |field| (table, field)))
            .fold(String::new(), |mut text, (table, field)| {
                let head = format!("ADD TABLE \"{table}\"\n\n");
                if !text.contains(&head) {
                    text.push_str(&head);
                }
                text + &format!("ADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n")
            });
        text + "ADD SEQUENCE \"seqab\"\n\n"
    };
    databases(&[("dba", tables("dba")), ("dbb", tables("dbb"))], &[])
}

/// Each program with its lookup keys, sorted and joined by spaces.
#[track_caller]
fn assert_keys(schema: &Schema, programs: &[(&str, &str, &str)]) {
    let mut wrong = String::new();
    for (step, source, expected) in programs {
        let (keys, _) = keys_and_tables(source, schema);
        let found = keys.join(" ");
        if found != *expected {
            wrong.push_str(&format!(
                "{step}: \"{found}\", not \"{expected}\": {source:?}\n"
            ));
        }
    }
    assert!(wrong.is_empty(), "{wrong}");
}

const NAME_PROGRAMS: &[(&str, &str, &str)] = &[
    ("MN01", "FIND FIRST acct.", "t*:acct"),
    (
        "MN02",
        "FIND FIRST dbb.acct.\nDISPLAY dbb.acct.k.",
        "t:dbb/acct",
    ),
    (
        "MN03",
        "DEFINE BUFFER b FOR dbb.acct.\nFIND FIRST b.\nDISPLAY k.",
        "t:dbb/acct",
    ),
    ("MN04", "FIND FIRST dbc.acct.", "t*:acct t:dbc/acct"),
    ("MN05", "FIND FIRST onl.\nFIND FIRST inv.", "t*:inv t*:onl"),
    (
        "MN06",
        "FIND FIRST invo.\nFIND FIRST onlyb.\nFIND FIRST dbb.onl.",
        "t*:invo t*:onlyb t:dbb/onl",
    ),
    ("MN07", "FIND FIRST item.", "t*:item"),
    ("MN08", "DEFINE TEMP-TABLE tt LIKE acct.", "t*:acct"),
    ("MN09", "DEFINE VARIABLE v LIKE acct.k.", "q:acct t*:acct"),
    (
        "MN10",
        "DEFINE BUFFER b FOR acct.\nDEFINE QUERY q FOR acct.\nDISPLAY CAN-FIND(FIRST acct).",
        "t*:acct",
    ),
    (
        "MN11 temp-table",
        "DEFINE TEMP-TABLE acct FIELD z AS INTEGER.\nFIND FIRST acct.\nDISPLAY acct.z.",
        "q:acct",
    ),
    (
        "MN11 buffer",
        "DEFINE BUFFER acct FOR dbb.acct.\nFIND FIRST acct.\nDISPLAY acct.kb.",
        "q:acct t:dbb/acct",
    ),
    (
        "MN12",
        "FOR EACH dba.acct NO-LOCK, EACH dbb.acct NO-LOCK:\nEND.",
        "t:dba/acct t:dbb/acct",
    ),
    (
        "MN13",
        "DISPLAY dbb.acct.kb.\nDISPLAY dba.acct.kb.",
        "t:dba/acct t:dbb/acct",
    ),
    ("MN14", "FIND FIRST dba.onlyb.", "t:dba/onlyb"),
    ("MN19", "FIND FIRST _fil NO-ERROR.", "t*:_fil"),
    (
        "MN20",
        "FOR EACH dba.acct NO-LOCK, EACH dbb.onlyb NO-LOCK:\nDISPLAY y k.\nEND.",
        "t*:y t:dba/acct t:dbb/onlyb",
    ),
    (
        "MN21",
        "FIND FIRST dbb.inv.\nFIND FIRST acc.",
        "t*:acc t:dbb/inv",
    ),
    ("MN22", "FIND FIRST _zz.", "t*:_zz"),
    (
        "MN24",
        "FIND FIRST _sequen.\nFIND FIRST dbb._file-t.",
        "t*:_sequen t:dbb/_file-t",
    ),
    (
        "MN26",
        "FIND FIRST onl.\nFIND FIRST acct.",
        "t*:acct t*:onl",
    ),
];

// MN: record names, their qualifiers and their abbreviations.
#[test]
fn the_keys_of_the_name_programs() {
    let schema = run_schema(&[]);
    assert_keys(&schema, NAME_PROGRAMS);
}

// The abbreviations of tables that a run adds (MN23, MN25, MN27).
#[test]
fn the_keys_of_an_abbreviation_of_tables_of_two_databases() {
    let schema = run_schema(&[
        ("dba", "wza", &["k"]),
        ("dba", "wzb", &["k"]),
        ("dbb", "wzc", &["w"]),
    ]);
    assert_keys(
        &schema,
        &[
            (
                "MN23",
                "FIND FIRST wz.\nFIND FIRST dba.wz.\nFIND FIRST dbb.wz.",
                "t*:wz t:dba/wz t:dbb/wz",
            ),
            ("MN25", "FIND FIRST wz.", "t*:wz"),
            (
                "MN27",
                "FIND FIRST wz NO-ERROR.\nMESSAGE wz.x.",
                "q:wz t*:wz",
            ),
        ],
    );
}

// A table named `dbb` beside the database `dbb` (MN15, MN17, MN18).
#[test]
fn the_keys_of_a_table_that_has_the_name_of_a_database() {
    let schema = run_schema(&[("dba", "dbb", &["acct", "fa"])]);
    assert_keys(
        &schema,
        &[
            (
                "MN15 record",
                "FIND FIRST dbb.acct.\nDISPLAY dbb.acct.kb.",
                "t:dbb/acct",
            ),
            (
                "MN15 field",
                "FIND FIRST dbb.\nDISPLAY dbb.fa.",
                "t*:dbb t:dbb/fa",
            ),
            (
                "MN17",
                "DEFINE TEMP-TABLE ttx FIELD acct AS INTEGER.\nDEFINE BUFFER dbb FOR ttx.\n\
                 FIND FIRST dbb.acct.\nDISPLAY dbb.acct.kb.",
                "t:dbb/acct",
            ),
            ("MN18", "DISPLAY dbb.fa.", "t*:dbb t:dbb/fa"),
        ],
    );
}

// MS: a sequence name has no abbreviation and no binding.
#[test]
fn the_keys_of_the_sequence_programs() {
    let schema = run_schema(&[]);
    assert_keys(
        &schema,
        &[
            ("MS01", "DISPLAY NEXT-VALUE(seqab).", "s*:seqab"),
            (
                "MS02",
                "DISPLAY NEXT-VALUE(seqab, dbb).\nDISPLAY NEXT-VALUE(seqa).",
                "s*:seqa s:dbb/seqab",
            ),
            ("MS03", "DISPLAY NEXT-VALUE(seqa, dbb).", "s:dbb/seqa"),
            (
                "MS04",
                "DISPLAY CURRENT-VALUE(seqab, dictdb).",
                "s:dba/seqab",
            ),
            ("MS05", "DISPLAY NEXT-VALUE(seqzz).", "s*:seqzz"),
        ],
    );
}

// MD: a name that is built at run time.
#[test]
fn the_keys_of_the_run_time_name_programs() {
    let schema = run_schema(&[]);
    let buffer = |name: &str| {
        format!("DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE BUFFER h FOR TABLE \"{name}\".")
    };
    let [bare, dba, dbb, abbreviated, catalog] =
        ["acct", "dba.acct", "dbb.acct", "acc", "_file"].map(buffer);
    assert_keys(
        &schema,
        &[
            ("MD01 bare", &bare, "tr:acct"),
            ("MD01 dba", &dba, "t:dba/acct"),
            ("MD01 dbb", &dbb, "t:dbb/acct"),
            ("MD01 abbreviation", &abbreviated, "tr:acc"),
            ("MD05", &catalog, "tr:_file"),
        ],
    );
}

const BOUND: &str = "t*:acct t:dba/acct";
const BOTH: &str = "t*:acct t:dba/acct t:dbb/acct";
const BINDING_PROGRAMS: &[(&str, &str, &str)] = &[
    (
        "MB01",
        "FIND FIRST dba.acct.\nDISPLAY acct.k.",
        "q:acct t*:acct t:dba/acct",
    ),
    ("MB02", "FIND FIRST dba.acct.\nFIND NEXT acct.", BOUND),
    (
        "MB03",
        "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nDISPLAY acct.k.",
        "q:acct t*:acct t:dba/acct t:dbb/acct",
    ),
    ("MB06", "DO FOR dba.acct:\nEND.\nFIND FIRST acct.", BOUND),
    (
        "MB08",
        "FIND FIRST dba.acct.\nPROCEDURE pr:\nFIND FIRST acct.\nEND PROCEDURE.",
        BOUND,
    ),
    (
        "MB11",
        "FIND FIRST dba.acct.\nDEFINE TEMP-TABLE tt LIKE acct.",
        BOUND,
    ),
    (
        "MB12",
        "DEFINE BUFFER acct FOR dba.acct.\nDEFINE VARIABLE v LIKE acct.ka.",
        "q:acct t:dba/acct",
    ),
    (
        "MB13",
        "FIND FIRST _file.\nFIND FIRST dbb._file.",
        "t*:_file t:dbb/_file",
    ),
    (
        "MB15",
        "FIND FIRST dba.acct.\nFIND FIRST acc.",
        "t*:acc t:dba/acct",
    ),
    (
        "MB16",
        "FIND FIRST dbb.itemx.\nFIND FIRST item.",
        "t*:item t:dbb/itemx",
    ),
    (
        "MB19",
        "FIND FIRST p.\nFIND FIRST dba.q OF p.\nFIND FIRST q.",
        "t*:p t*:q t:dba/q",
    ),
    (
        "MB23",
        "ON WRITE OF dba.acct DO:\nFIND FIRST acct.\nEND.",
        BOUND,
    ),
    ("MB28", "DEFINE DATASET dsx FOR dba.acct.", "t*:acct t*:dba"),
    (
        "MB32",
        "TRIGGER PROCEDURE FOR WRITE OF dba.onlya.\nFOR EACH dba.acct:\nEND.\nFIND FIRST acct.",
        "t*:acct t:dba/acct t:dba/onlya",
    ),
    (
        "MB34",
        "FIND FIRST dba.acct.\nFOR EACH dbb.acct:\nFIND FIRST acct.\nEND.",
        BOTH,
    ),
    (
        "MB36",
        "DEFINE INPUT PARAMETER pp LIKE dba.acct.ka.\nFIND FIRST acct.",
        BOUND,
    ),
    (
        "MB37",
        "DEFINE VARIABLE h AS HANDLE.\nh = BUFFER dba.acct:HANDLE.",
        "t:dba/acct",
    ),
    (
        "MB44",
        "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST acc.",
        "t*:acc t:dba/acct t:dbb/acct",
    ),
    ("MB45", "FIND FIRST xx.acct.", "t*:acct t:xx/acct"),
    (
        "MB54",
        "DO FOR dba.acct:\nFIND FIRST dictdb.acct.\nEND.",
        "t:dba/acct",
    ),
    (
        "MB62",
        "DEFINE PARAMETER BUFFER pb2 FOR dba.acct.\nFIND FIRST acct.",
        BOUND,
    ),
    ("MB63", "IMPORT dba.acct.\nFIND FIRST acct.", BOUND),
];

// MB: what a statement binds does not change which names a change can reach.
#[test]
fn the_keys_of_the_binding_programs() {
    let schema = run_schema(&[]);
    assert_keys(&schema, BINDING_PROGRAMS);
}
