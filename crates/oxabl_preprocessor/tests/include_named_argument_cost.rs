//! The cost of branch tracking in a chain of includes that each pass many named
//! arguments, as a count of the arguments that the tracking reads. The speed is
//! the `tracked/include_arguments` benchmarks of `preprocessor_bench`. All
//! fixtures are synthetic ABL.

use std::path::PathBuf;

use oxabl_common::{FileId, test_tally};
use oxabl_preprocessor::{BranchState, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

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

/// Each include reads the arguments of the include directly around it once, and
/// of no include further out: a walk over them all grows with the square of the
/// depth.
fn check(includer_unknown: bool, expected: BranchState, shape: (usize, usize, usize)) {
    let (depth, arguments, roots) = shape;
    let (fs, root) = chain(depth, arguments, roots);
    let paths = vec![PathBuf::from("/inc")];
    let label = format!("include arguments, includer unknown: {includer_unknown}");
    let result = test_tally::within(
        || label.clone(),
        || {
            Preprocessor::new(&fs, &paths)
                .with_branch_tracking(true)
                .with_includer_unknown(includer_unknown)
                .process(FileId::new(1), &root)
                .unwrap()
        },
    );
    let states: Vec<BranchState> = result.branches.iter().map(|b| b.state).collect();
    assert_eq!(states, vec![expected; roots]);
    let read: usize = test_tally::counts()
        .expect("a test build counts")
        .into_iter()
        .filter(|(of, event, _)| *of == label && *event == "preprocessor.argument-walk")
        .map(|(_, _, n)| n)
        .sum();
    // `f0.i` has no argument, so the walk starts in `f2.i`.
    assert_eq!(read, roots * (depth - 2) * arguments);
}

#[test]
fn a_chain_of_includes_reads_the_arguments_of_the_include_around_once() {
    // `a0_0` is no argument of any include here, so the condition is decided.
    check(false, BranchState::NotTaken, (30, 200, 4));
}

#[test]
fn the_same_chain_reads_as_many_without_the_includer() {
    // The includer may define `a0_0`, so the condition is not decided. Every
    // argument is saved in each include.
    check(true, BranchState::Undecided, (10, 1500, 2));
}
