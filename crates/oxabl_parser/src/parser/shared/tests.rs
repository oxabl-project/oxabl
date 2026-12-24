use std::hash::BuildHasher;
use std::ops::Range;
use std::sync::Arc;

use oxabl_lexer::{Kind, tokenize};
use rustc_hash::FxBuildHasher;

use super::{Parser, StatementCache, StatementCacheLimits};

fn cache() -> StatementCache {
    StatementCache::new(StatementCacheLimits {
        held_bytes_max: 1 << 20,
        region_bytes_min: 0,
    })
}

fn len(text: &str) -> u32 {
    u32::try_from(text.len()).expect("a short text")
}

/// Parse `source` with `regions` and check the program against a parse with
/// none, with the comment table and without.
fn check(cache: &StatementCache, source: &str, regions: &[Range<u32>], comments: bool) {
    let tokens = tokenize(source);
    let parser = || {
        let parser = Parser::new(&tokens, source);
        if comments {
            parser
        } else {
            parser.without_comments()
        }
    };
    let shared = parser()
        .with_shared_regions(cache, regions.iter().cloned())
        .parse_program();
    let full = parser().parse_program();
    assert_eq!(
        format!("{shared:?}"),
        format!("{full:?}"),
        "{regions:?} of {source:?}"
    );
}

/// Parse `region` between `before` and `after`; true when a run was pasted.
fn pasted(cache: &StatementCache, before: &str, region: &str, after: &str) -> bool {
    let source = format!("{before}{region}{after}");
    let start = len(before);
    let pastes = cache.pastes();
    let range = start..start + len(region);
    check(cache, &source, std::slice::from_ref(&range), false);
    cache.pastes() > pastes
}

/// The first parse meets the region, the second records it and the third
/// pastes it.
fn assert_third_pastes(region: &str, around: [(&str, &str); 3]) {
    let cache = cache();
    let [first, second, third] = around;
    assert!(!pasted(&cache, first.0, region, first.1));
    assert!(!pasted(&cache, second.0, region, second.1));
    assert!(pasted(&cache, third.0, region, third.1), "{region:?}");
}

const THREE: &str = "a = b + 1.\nIF a THEN DO:\n  MESSAGE a \"text\".\nEND.\nc = a.\n";

#[test]
fn a_run_is_pasted_at_another_place_among_other_names() {
    assert_third_pastes(
        THREE,
        [
            ("", ""),
            ("x = y.\n", "z = 1.\n"),
            (
                "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nb = 2.\n",
                "d = c.\n",
            ),
        ],
    );
}

#[test]
fn a_run_is_pasted_into_a_block_body() {
    assert_third_pastes(THREE, [("DO:\n", "END.\n"); 3]);
}

#[test]
fn a_run_recorded_at_the_top_is_pasted_into_a_block_and_back() {
    let around = [("", ""), ("", ""), ("REPEAT:\n", "END.\n")];
    assert_third_pastes(THREE, around);
    let around = [("DO:\n", "END.\n"), ("DO:\n", "END.\n"), ("", "")];
    assert_third_pastes(THREE, around);
}

#[test]
fn a_region_that_ends_inside_a_statement() {
    let region = "a = 1.\nb = 2.\nc = 3";
    assert_third_pastes(region, [("", ".\n"), ("", " + 4.\n"), ("", " * a.\n")]);
}

#[test]
fn a_region_that_opens_a_block_it_does_not_close() {
    let region = "a = 1.\nb = 2.\nDO:\n  c = 3.\n";
    assert_third_pastes(
        region,
        [("", "END.\n"), ("", "d = 4.\nEND.\n"), ("", "END.\n")],
    );
}

#[test]
fn a_region_with_a_parse_error() {
    let region = "a = 1.\nb = 2.\n) ) ).\nc = 3.\n";
    assert_third_pastes(region, [("", ""), ("x = 1.\n", ""), ("y = 1.\n", "")]);

    let cache = cache();
    for _ in 0..3 {
        assert!(!pasted(&cache, "", ") ) ).\nb = 2.\nc = 3.\n", ""));
    }

    // The block parses; the error in its body is not of the run.
    let region = "a = 1.\nz = 0.\nDO:\n  ) ).\nEND.\nb = 2.\n";
    assert_third_pastes(region, [("", ""); 3]);
}

#[test]
fn a_region_that_ends_inside_the_next_keyword() {
    let region = "a = 1.\nIF a THEN b = 2.\nEL";
    let cache = cache();
    pasted(&cache, "", region, "Sx = 3.\n");
    pasted(&cache, "", region, "Sx = 3.\n");
    pasted(&cache, "", region, "SE c = 3.\n");
}

#[test]
fn a_run_keeps_what_the_parse_dropped() {
    let region = "a = 1.\nDO PRESELECT EACH t WHERE t.f > 0:\n  b = 1.\nEND.\nc = 1.\nd = 2.\n";
    assert_third_pastes(
        region,
        [("", ""), ("x = y.\n", ""), ("z = 1.\nx = y.\n", "")],
    );
}

#[test]
fn a_run_keeps_its_case_ends() {
    // The text ends in a block, which is no error only when each `END` of the
    // text closes a `CASE`: the copy must count the one it did not parse.
    let region = "a = 1.\nCASE a:\n WHEN 1 THEN b = 1.\nEND CASE.\nc = 1.\nd = 2.\n";
    let after = "DO:\n e = 1.\n";
    assert_third_pastes(region, [("", after); 3]);
    // The `CASE` before the recorded run is not one of the run.
    let case = "CASE x:\n WHEN 1 THEN y = 1.\nEND CASE.\n";
    let closed = "DO:\n e = 1.\nEND.\nDO:\n e = 2.\n";
    assert_third_pastes(region, [("", after), (case, after), ("", closed)]);
}

#[test]
fn two_regions_of_one_hash_are_told_apart() {
    let cache = cache();
    let region = "a = 1.\nb = 2.\nc = 3.\n";
    pasted(&cache, "", region, "");
    pasted(&cache, "", region, "");
    let other = "x = 7.\ny = 8.\nz = 9.\n";
    let mut runs = cache.write();
    let entry = runs.held.drain().next().expect("a run").1;
    runs.held.insert(FxBuildHasher.hash_one(other), entry);
    drop(runs);
    assert!(!pasted(&cache, "", other, ""));
}

#[test]
fn a_run_with_other_tokens_is_not_pasted() {
    let region = "a = 1.\nb = 2.\nc = 3.\n";
    let changes: [fn(&mut super::Run); 3] = [
        |run| run.kinds_hash ^= 1,
        |run| run.end += 1,
        |run| run.start += 1,
    ];
    for change in changes {
        let cache = cache();
        pasted(&cache, "", region, "");
        pasted(&cache, "", region, "");
        let mut runs = cache.write();
        let entry = runs.held.values_mut().next().expect("a run");
        change(Arc::get_mut(&mut entry.run).expect("the only owner"));
        drop(runs);
        assert!(!pasted(&cache, "", region, ""));
    }
}

#[test]
fn the_hash_of_the_kinds_tells_their_order_and_each_kind() {
    let hash = |text: &str| super::hash_kinds(&tokenize(text));
    assert_eq!(hash("a = b + 1."), hash("c = d + 2."));
    let others = [
        "a = 1 + b.",
        "a + b = 1.",
        "1 = b + a.",
        "a = b - 1.",
        "a = b + 1:",
    ];
    for other in others {
        assert_ne!(hash("a = b + 1."), hash(other), "{other}");
    }
}

#[test]
fn a_region_that_goes_past_a_case_branch() {
    let region = "a = 1.\nb = 2.\nWHEN 2 THEN c = 3.\n d = 4.\n";
    let cache = cache();
    for _ in 0..3 {
        pasted(&cache, "CASE x:\n WHEN 1 THEN ", region, "END CASE.\n");
    }
    let region = "a = 1.\nb = 2.\nOTHERWISE c = 3.\n d = 4.\n";
    for _ in 0..3 {
        pasted(&cache, "CASE x:\n WHEN 1 THEN ", region, "END CASE.\n");
    }
}

#[test]
fn methods_of_a_class_body() {
    let region = "METHOD PUBLIC VOID A():\n  x = 1.\nEND METHOD.\n\
                  METHOD PUBLIC VOID B():\nEND METHOD.\n\
                  METHOD PUBLIC VOID C():\nEND METHOD.\n";
    assert_third_pastes(
        region,
        [
            ("CLASS one:\n", "END CLASS.\n"),
            ("CLASS two:\n", "END CLASS.\n"),
            ("CLASS three:\n", "END CLASS.\n"),
        ],
    );
}

#[test]
fn a_run_of_an_interface_is_not_one_of_a_class() {
    let region = "METHOD PUBLIC VOID A().\nMETHOD PUBLIC VOID B().\nMETHOD PUBLIC VOID C().\n";
    let cache = cache();
    let interface = ("INTERFACE i:\n", "END INTERFACE.\n");
    pasted(&cache, interface.0, region, interface.1);
    pasted(&cache, interface.0, region, interface.1);
    assert!(!pasted(&cache, "CLASS c:\n", region, "END CLASS.\n"));
    assert!(pasted(&cache, interface.0, region, interface.1));
}

#[test]
fn a_run_is_not_pasted_under_other_imports() {
    let region = "x = Foo:Bar().\ny = 2.\nz = 3.\n";
    let cache = cache();
    let imports = "USING p.Foo.\n";
    pasted(&cache, imports, region, "");
    pasted(&cache, imports, region, "");
    assert!(!pasted(&cache, "USING p.Other.\n", region, ""));
    assert!(!pasted(&cache, "", region, ""));
    assert!(pasted(&cache, imports, region, ""));
}

#[test]
fn a_run_is_not_pasted_where_a_keyword_names_another_method() {
    let region = "  Display().\n  x = 1.\n  y = 2.\n";
    let declares = (
        "CLASS c:\n METHOD PUBLIC VOID Display():\n END METHOD.\n METHOD PUBLIC VOID R():\n",
        " END METHOD.\nEND CLASS.\n",
    );
    let cache = cache();
    pasted(&cache, declares.0, region, declares.1);
    pasted(&cache, declares.0, region, declares.1);
    assert!(!pasted(
        &cache,
        "PROCEDURE p:\n",
        region,
        "END PROCEDURE.\n"
    ));
    assert!(pasted(&cache, declares.0, region, declares.1));
}

#[test]
fn a_region_in_a_region() {
    let inner = "a = 1.\nb = 2.\nc = 3.\n";
    let outer = format!("d = 4.\n{inner}e = 5.\nf = 6.\n");
    let cache = cache();
    for _ in 0..3 {
        pasted(&cache, "", inner, "");
    }
    assert_eq!(cache.pastes(), 1);
    let parse = |before: &str| {
        let source = format!("{before}{outer}");
        let start = len(before);
        let inner_start = start + len("d = 4.\n");
        let regions = [
            start..start + len(&outer),
            inner_start..inner_start + len(inner),
        ];
        let pastes = cache.pastes();
        check(&cache, &source, &regions, false);
        cache.pastes() - pastes
    };
    // The inner run is pasted while the outer one is parsed and recorded.
    assert_eq!(parse(""), 1);
    assert_eq!(parse("x = 1.\n"), 1);
    assert_eq!(parse("y = 1.\n"), 1);
    assert_eq!(parse("y = 1.\n"), 1);
}

#[test]
fn a_run_keeps_the_method_words_asked_around_a_region_in_it() {
    let inner = "a = 1.\nb = 2.\nc = 3.\n";
    let outer = format!("  Display().\n{inner}  Display().\n  x = 1.\n  y = 2.\n");
    let cache = cache();
    let parse = |(before, after): (&str, &str)| {
        let source = format!("{before}{outer}{after}");
        let start = len(before);
        let inner_start = start + len("  Display().\n");
        let regions = [
            start..start + len(&outer),
            inner_start..inner_start + len(inner),
        ];
        check(&cache, &source, &regions, false);
    };
    let declares = (
        "CLASS c:\n METHOD PUBLIC VOID Display():\n END METHOD.\n METHOD PUBLIC VOID R():\n",
        " END METHOD.\nEND CLASS.\n",
    );
    // The second parse records the outer region and meets the inner one again.
    parse(declares);
    parse(declares);
    let pastes = cache.pastes();
    parse(declares);
    assert!(cache.pastes() > pastes);
    parse(("PROCEDURE p:\n", "END PROCEDURE.\n"));
}

#[test]
fn only_a_declaration_names_a_method() {
    let declares = |source: &str, kind| {
        let tokens = tokenize(source);
        Parser::new(&tokens, source).declares_method_named(kind)
    };
    let source = "METHOD PUBLIC VOID Display(): END METHOD. MESSAGE (1).";
    assert!(declares(source, Kind::Display));
    assert!(!declares(source, Kind::Message));
    assert!(!declares("o:METHOD(1).", Kind::Method));
}

#[test]
fn a_region_of_preprocessor_text() {
    let region = "&IF DEFINED(x) &THEN\n  a = 1.\n&ELSEIF b &THEN\n  a = 2.\n&ELSE\n  a = 3.\n\
                  &ENDIF\n&SCOPED-DEFINE y 4\nb = 2.\nc = 3.\n";
    assert_third_pastes(region, [("", ""), ("x = 1.\n", ""), ("DO:\n", "END.\n")]);

    // A region that ends before its `&ENDIF`.
    let region = "a = 1.\nb = 2.\n&IF DEFINED(x) &THEN\n  c = 3.\n";
    assert_third_pastes(
        region,
        [("", "&ENDIF\n"), ("", "&ELSE\n&ENDIF\n"), ("", "&ENDIF\n")],
    );

    // A region that lies in one branch.
    let region = "a = 1.\nb = 2.\nc = 3.\n&ELSE\nd = 4.\n";
    let cache = cache();
    for _ in 0..3 {
        pasted(&cache, "&IF x &THEN\n", region, "&ENDIF\n");
    }
}

#[test]
fn comments_kept_or_not() {
    let region = "/* one */\na = 1. // two\nb = /* three */ 2.\nc = 3.\n";
    for first in [false, true] {
        let cache = cache();
        let range = 0..len(region);
        check(&cache, region, std::slice::from_ref(&range), first);
        check(&cache, region, std::slice::from_ref(&range), first);
        check(&cache, region, std::slice::from_ref(&range), !first);
        assert_eq!(cache.pastes(), 1);
    }
}

#[test]
fn a_run_is_not_pasted_below_the_nesting_limit() {
    let region = "DO:\n DO:\n  a = 1.\n END.\nEND.\nb = 2.\nc = 3.\n";
    // The limit is deeper than a test thread's stack takes in a debug build.
    let test = std::thread::Builder::new().stack_size(64 << 20);
    let run = test.spawn(move || {
        let cache = cache();
        pasted(&cache, "", region, "");
        pasted(&cache, "", region, "");
        let around = Parser::MAX_NESTING - 8..=Parser::MAX_NESTING;
        for depth in around {
            let before = "DO:\n".repeat(depth as usize);
            let after = "END.\n".repeat(depth as usize);
            pasted(&cache, &before, region, &after);
        }
        assert!(cache.pastes() > 0);

        // A pasted run counts towards the depth of a run recorded around it.
        let inner = format!("{region}g = 1.\n");
        let outer = format!("x = 1.\n{inner}y = 2.\nz = 3.\n");
        let nested = |depth: u32| {
            let before = "DO:\n".repeat(depth as usize);
            let source = format!("{before}{outer}{}", "END.\n".repeat(depth as usize));
            let start = len(&before);
            let inner_start = start + len("x = 1.\n");
            let regions = [
                start..start + len(&outer),
                inner_start..inner_start + len(&inner),
            ];
            check(&cache, &source, &regions, false);
        };
        for _ in 0..3 {
            pasted(&cache, "", &inner, "");
        }
        nested(0);
        nested(0);
        for depth in Parser::MAX_NESTING - 8..=Parser::MAX_NESTING {
            nested(depth);
        }
    });
    run.expect("a thread").join().expect("no failure");
}

/// Every kind of statement that the parser treats in its own way at a
/// boundary.
const MIXED: &str = "USING p.q.\n\
    a = 1.\n\
    a = 1.\n\
    CASE a:\n WHEN 1 THEN b = 1.\n  b = 2.\n OTHERWISE b = 3.\n  b = 4.\nEND CASE.\n\
    IF a THEN b = 1.\nELSE b = 2.\n\
    DO ON ERROR UNDO, THROW:\n  MESSAGE a.\n  CATCH e AS p.q:\n  END CATCH.\nEND.\n\
    ON CHOOSE OF b DO:\n  RUN x.p.\nEND.\n\
    CREATE BUFFER h FOR TABLE t.,\n\
    DISPLAY a WITH FRAME f.\n\
    ) .\n\
    FIND FIRST t WHERE t.f = 1 NO-LOCK NO-ERROR.\n";

/// Statements whose nodes keep a part of their own: a box, a type argument, the
/// words that lead a statement the parser skips.
#[test]
fn a_run_of_statements_with_boxed_parts() {
    let forms = [
        "DEFINE TEMP-TABLE tt NO-UNDO NAMESPACE-URI \"u\" LIKE t FIELD f AS INTEGER INDEX i f.",
        "DEFINE DATASET ds SERIALIZE-NAME \"s\" FOR tt, uu DATA-RELATION r FOR tt, uu RELATION-FIELDS (f, g).",
        "DEFINE VARIABLE v AS acme.Map<acme.Key, acme.List<acme.Item>> NO-UNDO.",
        "v = NEW acme.List<acme.Item>(1).",
        "CREATE WIDGET-POOL \"p\".",
        "CREATE BUTTON h ASSIGN ROW = 1 LABEL = \"b\".",
        "ON WRITE OF t NEW BUFFER n OLD BUFFER o DO: n.f = o.f. END.",
        "OPEN QUERY q FOR EACH t WHERE t.f = 1 NO-LOCK.",
        "PUT STREAM s UNFORMATTED a SKIP.",
        "FORM a b WITH FRAME f.",
    ];
    for form in forms {
        let region = format!("a = 1.\n{form}\nc = 3.\n");
        assert_third_pastes(
            &region,
            [
                ("", ""),
                ("x = y.\n", ""),
                ("z = f(x, n, o).\n", "d = 1.\n"),
            ],
        );
    }
}

#[test]
fn any_region_gives_the_tree_of_a_full_parse() {
    let cache = cache();
    let end_of_text = len(MIXED);
    let starts =
        (0..end_of_text).filter(|&at| at == 0 || MIXED.as_bytes()[at as usize - 1] <= b' ');
    for start in starts {
        for end in (start + 4..=end_of_text).step_by(3).chain([end_of_text]) {
            let region = start..end;
            for _ in 0..3 {
                check(&cache, MIXED, std::slice::from_ref(&region), false);
            }
        }
    }
    assert!(cache.pastes() > 100, "{}", cache.pastes());
}

#[test]
fn a_full_cache_drops_runs_to_keep_its_limit() {
    let limits = StatementCacheLimits {
        held_bytes_max: 16 << 10,
        region_bytes_min: 0,
    };
    let cache = StatementCache::new(limits);
    for i in 0..64 {
        let region = format!("a{i} = 1.\nb{i} = 2.\nc{i} = 3.\n");
        for _ in 0..3 {
            pasted(&cache, "", &region, "");
            assert!(cache.held_bytes() <= limits.held_bytes_max);
            let runs = cache.read();
            let costs = runs.held.values().map(|entry| entry.run.cost_bytes());
            assert_eq!(costs.sum::<usize>(), cache.held_bytes());
        }
    }
    assert_eq!(cache.pastes(), 64);
    assert!(cache.read().held.len() > 2);
}

#[test]
fn regions_met_in_turn_are_each_recorded() {
    let cache = cache();
    let other = "x = 7.\ny = 8.\nz = 9.\n";
    for _ in 0..2 {
        pasted(&cache, "", THREE, "");
        pasted(&cache, "", other, "");
    }
    assert!(pasted(&cache, "", THREE, ""));
    assert!(pasted(&cache, "", other, ""));
}

#[cfg(debug_assertions)]
#[test]
fn a_parse_with_a_paste_is_checked() {
    let cache = cache();
    pasted(&cache, "", THREE, "");
    pasted(&cache, "", THREE, "");
    let tokens = tokenize(THREE);
    let range = 0..len(THREE);
    let mut parser = Parser::new(&tokens, THREE).with_shared_regions(&cache, [range]);
    parser.read_program(|| {});
    assert!(parser.has_pasted());
}

#[cfg(debug_assertions)]
#[test]
#[should_panic(expected = "the pasted runs give another tree")]
fn the_check_of_a_paste_stops_at_another_tree() {
    let program = |source: &str| Parser::new(&tokenize(source), source).parse_program();
    let source = "a = 1.";
    Parser::new(&tokenize(source), source).assert_full_parse(&program("a = 2."));
}

#[test]
fn a_run_too_large_for_the_cache_and_a_small_region_are_not_kept() {
    let small = StatementCache::new(StatementCacheLimits {
        held_bytes_max: 256,
        region_bytes_min: 0,
    });
    let large_min = StatementCache::new(StatementCacheLimits {
        held_bytes_max: 1 << 20,
        region_bytes_min: 1 << 10,
    });
    for cache in [small, large_min] {
        for _ in 0..4 {
            assert!(!pasted(&cache, "", THREE, ""));
        }
        assert_eq!(cache.held_bytes(), 0);
    }
}
