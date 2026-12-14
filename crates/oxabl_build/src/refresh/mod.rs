mod analyse;
mod assemble;
mod binary;
mod convert;
mod cutoff;
mod files;
mod identity;
mod intern;
mod listing;
mod outcome;
pub(crate) mod parallel;
mod probe;
mod session;
mod settle;
mod snapshot;
mod tokens;
mod walk;

pub(crate) use listing::{is_rcode_name, is_temp_name};
pub use outcome::{Content, Delta, Observed, Outcome};
pub(crate) use probe::{RACY_NS, Stat, now_ns};
pub use session::{Request, run};
pub use settle::Analyses;

use crate::error::BuildError;
use crate::store::StoreError;

/// Why a refresh stopped.
#[derive(Debug)]
pub enum RefreshError {
    Store(StoreError),
    Build(BuildError),
}

impl From<StoreError> for RefreshError {
    fn from(error: StoreError) -> Self {
        RefreshError::Store(error)
    }
}

impl From<BuildError> for RefreshError {
    fn from(error: BuildError) -> Self {
        RefreshError::Build(error)
    }
}
