mod condition;
mod preprocessor;
mod scan;
mod span_tree;
mod var_table;

pub use preprocessor::{MAX_INCLUDE_DEPTH, Preprocessor};
pub use scan::string_references;
pub use span_tree::{
    BranchDirective, BranchState, DefineDirective, DefineSite, ElidedKind, ElidedReference,
    IfBranch, IncludeArguments, PreprocessedFile, ResolvedInclude, SkippedBranch, SkippedInclude,
    SkippedText, SpanNode, TextLoss, TextLossKind, UnreadableInclude, UnresolvedInclude,
};
pub use var_table::PreprocVarTable;
// Re-exported so a caller can describe the compile environment without also
// depending on the workspace crate.
pub use oxabl_workspace::PreprocessorConfig;
