//! [`TokenCache::tokenize`] gives the tokens of [`tokenize`](crate::tokenize)
//! at each edge of a region, and copies where it can.

use std::ops::Range;
use std::sync::atomic::Ordering::Relaxed;

use crate::{CacheLimits, TokenCache, tokenize};

const ROOMY: CacheLimits = CacheLimits {
    held_bytes_max: 1 << 20,
    region_bytes_min: 0,
};

/// Three lines that lex to the same tokens wherever they stand.
const PLAIN: &str = "a = 1.\nb = 2.\nc = 3.\n";

fn range(start: usize, end: usize) -> Range<u32> {
    u32::try_from(start).unwrap()..u32::try_from(end).unwrap()
}

/// Lex `source` with `regions`, and give the number of regions copied.
fn copies(cache: &TokenCache, source: &str, regions: &[Range<u32>]) -> usize {
    let before = cache.copies.load(Relaxed);
    let tokens = cache.tokenize(source, regions.iter().cloned());
    assert_eq!(tokens, tokenize(source), "source: {source:?}");
    cache.copies.load(Relaxed) - before
}

/// Lex `prefix`, `region` and `suffix` as one text three times: a text is met,
/// then kept, then found. Gives the copies of the last time.
fn third_time(prefix: &str, region: &str, suffix: &str) -> usize {
    let cache = TokenCache::new(ROOMY);
    let source = format!("{prefix}{region}{suffix}");
    let regions = [range(prefix.len(), prefix.len() + region.len())];
    assert_eq!(copies(&cache, &source, &regions), 0, "met once: {source:?}");
    copies(&cache, &source, &regions);
    copies(&cache, &source, &regions)
}

#[test]
fn the_text_of_a_region_is_copied_from_the_second_time_on() {
    let cache = TokenCache::new(ROOMY);
    let regions = [range(5, 5 + PLAIN.len())];
    let source = format!("x = .{PLAIN}y = 9.\n");
    assert_eq!(copies(&cache, &source, &regions), 0);
    assert_eq!(cache.held_bytes(), 0, "a text met once is not kept");
    assert_eq!(copies(&cache, &source, &regions), 1);
    assert!(cache.held_bytes() > PLAIN.len());
    // Another text around the same region, at another place.
    let other = format!("/* other */\n{PLAIN}z.");
    assert_eq!(copies(&cache, &other, &[range(12, 12 + PLAIN.len())]), 1);
}

#[test]
fn a_token_that_joins_over_the_end_of_a_region_is_lexed_where_it_stands() {
    for (region, suffix) in [
        ("x = 1.\ny = 2.\nabc", "def.\n"),
        ("x = 1.\ny = 2.\nz = 12", "34.\n"),
        ("x = 1.\ny = 2.\nz = \"ab", "cd\".\n"),
        ("x = 1.\ny = \"a\nb\nc", "\".\n"),
        ("x = 1.\ny = 2. /* a\nb\n", " c */ z.\n"),
        ("x = 1.\ny = 2.\nz = 3 ~", "\n.\n"),
        ("x = 1.\ny = 2.\n{inc.i a", " b}\n"),
        ("x = 1.\ny = 2.\n{inc.i\na\n", "b}\n"),
        ("x = 1.\ny = 2.\n{&na", "me}.\n"),
        ("x = 1.\ny = 2.\n&IF", "DEF x &THEN\n&ENDIF\n"),
        ("x = 1.\ny = 2.\nNO", "-LOCK.\n"),
        ("x = 1.\ny = 2.\n{\n\n", "file.i}\n"),
    ] {
        assert_eq!(third_time("", region, suffix), 1, "{region:?} {suffix:?}");
    }
}

#[test]
fn a_token_that_joins_over_the_start_of_a_region_stops_the_copy() {
    for (prefix, region) in [
        ("abc", PLAIN),
        ("v = 12", "34.\ny = 2.\nz.\n"),
        ("v = \"", "a\" .\ny = 2.\nz.\n"),
        ("/* ", "a. */ x.\ny = 2.\nz.\n"),
        ("v = 1 ~", PLAIN),
        ("{inc.i ", "a}\ny = 2.\nz.\n"),
        ("{&na", "me}.\ny = 2.\nz.\n"),
        ("&GLOBAL-DEF", "INE v 1\ny = 2.\nz.\n"),
    ] {
        assert_eq!(third_time(prefix, region, ""), 0, "{prefix:?} {region:?}");
    }
}

#[test]
fn a_region_inside_a_directive_or_a_condition_is_not_copied() {
    // The first token is the same, and the lexer is in another state: the end
    // of the line ends the value, and `b&THEN` is two tokens in a condition.
    assert_eq!(third_time("&SCOPED-DEFINE v ", PLAIN, ""), 0);
    assert_eq!(third_time("&IF ", "a = 1.\ny = b&THEN.\nz.\n", ""), 0);
    // After the directive of the condition, the state is that of the start.
    assert_eq!(third_time("&IF TRUE &THEN\n", PLAIN, "&ENDIF\n"), 1);
}

#[test]
fn a_region_that_leaves_a_directive_open_hands_on_the_state() {
    let region = "a = 1.\n&SCOPED-DEFINE v one two\n";
    assert_eq!(third_time("", region, "x = 2.\n"), 1);
    assert_eq!(third_time("", "a = 1.\n&IF x\ny\n", "&THEN\n&ENDIF\n"), 1);
    assert_eq!(
        third_time("", "a.\n&GLOBAL-DEFINE v ~\nb\nc", " d\ne.\n"),
        1
    );
}

#[test]
fn a_region_with_no_line_before_its_last_one_has_no_run() {
    for region in ["", "x = 1.", "x = 1.\n\n\n", "\n\n\n", "  \n x"] {
        assert_eq!(third_time("a.\n", region, "\nb."), 0, "{region:?}");
    }
}

#[test]
fn a_region_that_does_not_fit_its_source_costs_a_miss() {
    let cache = TokenCache::new(ROOMY);
    let source = "é = 1.\ny = 2.\nz.\n";
    let end = source.len();
    for regions in [
        vec![range(1, source.len())],
        vec![range(0, end + 9)],
        vec![range(end, end + 9)],
        vec![range(8, 3)],
        vec![range(8, 12), range(0, source.len())],
    ] {
        for _ in 0..3 {
            copies(&cache, source, &regions);
        }
    }
}

#[test]
fn a_region_in_a_region_is_copied_when_the_outer_one_is_new() {
    let cache = TokenCache::new(ROOMY);
    let unit = |n: usize| format!("v = {n}.\n{PLAIN}w = {n}.\n");
    let regions = |source: &str| {
        let inner = source.find(PLAIN).unwrap();
        [range(0, source.len()), range(inner, inner + PLAIN.len())]
    };
    for n in 0..2 {
        copies(&cache, &unit(n), &regions(&unit(n)));
    }
    // Each outer text is new, and the inner one is copied.
    assert_eq!(copies(&cache, &unit(2), &regions(&unit(2))), 1);
    // The outer text again: copied whole, so the inner one is not looked up.
    assert_eq!(copies(&cache, &unit(2), &regions(&unit(2))), 1);
    assert_eq!(copies(&cache, &unit(2), &regions(&unit(2))), 1);
}

#[test]
fn regions_one_after_the_other_are_each_copied() {
    let cache = TokenCache::new(ROOMY);
    let source = format!("{PLAIN}{PLAIN}{PLAIN}");
    let regions: Vec<_> = (0..3)
        .map(|n| range(n * PLAIN.len(), (n + 1) * PLAIN.len()))
        .collect();
    // The first is met, the second is kept, the third is found.
    assert_eq!(copies(&cache, &source, &regions), 2);
    assert_eq!(copies(&cache, &source, &regions), 3);
}

#[test]
fn a_region_under_the_least_size_is_not_looked_up() {
    let cache = TokenCache::new(CacheLimits {
        region_bytes_min: u32::try_from(PLAIN.len()).unwrap() + 1,
        ..ROOMY
    });
    for _ in 0..3 {
        assert_eq!(copies(&cache, PLAIN, &[range(0, PLAIN.len())]), 0);
    }
    assert_eq!(cache.held_bytes(), 0);
}

#[test]
fn a_full_cache_stays_in_its_limit_and_keeps_what_is_used() {
    let limits = CacheLimits {
        held_bytes_max: 8 << 10,
        region_bytes_min: 0,
    };
    let cache = TokenCache::new(limits);
    let lex = |source: &str| copies(&cache, source, &[range(0, source.len())]);
    lex(PLAIN);
    lex(PLAIN);
    for n in 0..200 {
        let other = format!("v{n} = 1.\n{PLAIN}");
        lex(&other);
        lex(&other);
        assert!(cache.held_bytes() <= limits.held_bytes_max);
        assert!(
            cache.holds(PLAIN),
            "used before each new run, so it stays: {n}"
        );
        lex(PLAIN);
    }
    assert!(cache.held_bytes() > limits.held_bytes_max / 2, "it is full");
    assert!(!cache.holds(&format!("v0 = 1.\n{PLAIN}")), "dropped");
}

#[test]
fn a_run_over_its_share_of_the_limit_is_not_kept() {
    let cache = TokenCache::new(CacheLimits {
        held_bytes_max: 1 << 10,
        region_bytes_min: 0,
    });
    let large = PLAIN.repeat(20);
    let regions = [range(0, large.len())];
    assert_eq!(copies(&cache, &large, &regions), 0);
    // Lexed alone and copied, and not kept.
    assert_eq!(copies(&cache, &large, &regions), 1);
    assert!(!cache.holds(&large));
    assert_eq!(cache.held_bytes(), 0);
}

#[test]
fn a_region_is_found_by_its_bytes_and_not_by_its_hash() {
    let cache = TokenCache::new(ROOMY);
    cache.keep_under_the_hash_of(PLAIN, "a = 1.\nq(2).\nc.\n");
    for _ in 0..3 {
        assert_eq!(copies(&cache, PLAIN, &[range(0, PLAIN.len())]), 0);
    }
}
