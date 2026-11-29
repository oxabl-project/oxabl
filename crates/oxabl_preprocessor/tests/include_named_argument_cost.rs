//! The cost of branch tracking in a chain of includes that each pass many named
//! arguments. All fixtures are synthetic ABL.

use std::path::PathBuf;
use std::time::{Duration, Instant};

use oxabl_common::FileId;
use oxabl_preprocessor::{BranchState, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

/// How many times as long a run may take when one dimension of the input
/// doubles. Linear tracking takes about two times as long; a walk over the
/// arguments of every include around (quadratic in the depth) or a scan of what
/// an include saved for each argument (quadratic in the arguments) takes about
/// four times as long. The ratio of two runs of the same code does not move
/// when a faster path elsewhere changes the cost of an untracked run.
const LIMIT: f64 = 3.0;

/// `f0.i` to `f{depth-1}.i`, each passing `arguments` distinct named arguments
/// to the next, and a root that references `f0.i` `roots` times.
fn chain(depth: usize, arguments: usize, roots: usize) -> (InMemoryFileSystem, String) {
    let mut fs = InMemoryFileSystem::new();
    for level in 0..depth {
        let text = if level + 1 == depth {
            "&IF \"{&a0_0}\" = \"1\" &THEN\nA\n&ENDIF\n".to_string()
        } else {
            let arguments: String = (0..arguments)
                .map(|n| format!(" &a{}_{n}=1", level + 1))
                .collect();
            format!("{{f{}.i{arguments}}}\n", level + 1)
        };
        fs.insert(PathBuf::from(format!("/inc/f{level}.i")), text);
    }
    (fs, "{f0.i}\n".repeat(roots))
}

/// One tracked run: its time and its branch states.
fn tracked_run(
    fs: &InMemoryFileSystem,
    root: &str,
    includer_unknown: bool,
) -> (Duration, Vec<BranchState>) {
    let paths = vec![PathBuf::from("/inc")];
    let started = Instant::now();
    let result = Preprocessor::new(fs, &paths)
        .with_branch_tracking(true)
        .with_includer_unknown(includer_unknown)
        .process(FileId::new(1), root)
        .unwrap();
    let time = started.elapsed();
    (time, result.branches.iter().map(|b| b.state).collect())
}

/// Times the shape, then the shape with twice the depth and with twice the
/// arguments, and wants no ratio above [`LIMIT`]. The runs of the three shapes
/// alternate and each keeps its best time, so that a slow moment of the machine
/// hits all of them.
fn check(includer_unknown: bool, expected: BranchState, shape: (usize, usize, usize)) {
    let (depth, arguments, roots) = shape;
    let shapes = [
        ("base", (depth, arguments, roots)),
        ("depth", (depth * 2, arguments, roots)),
        ("arguments", (depth, arguments * 2, roots)),
    ];
    let inputs: Vec<_> = shapes
        .iter()
        .map(|&(_, (d, a, r))| chain(d, a, r))
        .collect();
    let mut best = [Duration::MAX; 3];
    for _ in 0..15 {
        for (slot, (fs, root)) in inputs.iter().enumerate() {
            let (time, states) = tracked_run(fs, root, includer_unknown);
            assert_eq!(states, vec![expected; roots]);
            best[slot] = best[slot].min(time);
        }
    }
    for slot in 1..3 {
        let ratio = best[slot].as_secs_f64() / best[0].as_secs_f64();
        assert!(
            ratio < LIMIT,
            "tracking {depth} includes of {arguments} arguments, {roots} times (includer unknown: {includer_unknown}), took {:?}; with twice the {} it took {:?}, {ratio:.1} times as long",
            best[0],
            shapes[slot].0,
            best[slot]
        );
    }
}

#[test]
fn a_chain_of_includes_with_many_named_arguments_costs_about_what_the_arguments_cost() {
    // `a0_0` is no argument of any include here, so the condition is decided.
    check(false, BranchState::NotTaken, (30, 200, 4));
}

#[test]
fn the_same_chain_costs_the_same_without_the_includer() {
    // The includer may define `a0_0`, so the condition is not decided. Every
    // argument is saved in each include, so a scan of what an include saved
    // for each argument shows in the cost of one include with many arguments.
    check(true, BranchState::Undecided, (10, 1500, 2));
}
