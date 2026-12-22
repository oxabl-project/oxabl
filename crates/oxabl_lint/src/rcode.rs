//! The rules of the group `rcode` (`docs/design/rcode-hygiene.md`).
//!
//! | Code  | Name            | What it reports |
//! |-------|-----------------|-----------------|
//! | BL001 | `shadowed-file` | a source or include file that an earlier PROPATH entry hides |
//! | BL002 | `orphan-rcode`  | r-code with no source |
//! | BL003 | `stale-rcode`   | r-code older than its source or an include |
//!
//! They judge the files of a project, not one analysis, so no run over a file
//! runs them. The caller judges the project and makes the findings here.

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan};

use crate::registry::{FnRule, RuleMeta, groups};

/// A file that an earlier PROPATH entry hides.
pub const BL001: &str = "BL001";
/// R-code with no source.
pub const BL002: &str = "BL002";
/// R-code older than its source or an include.
pub const BL003: &str = "BL003";

/// The rules, in code order.
pub(crate) fn rules() -> &'static [FnRule] {
    const RULES: &[FnRule] = &[
        FnRule::over_project(RuleMeta::new(
            BL001,
            "shadowed-file",
            groups::RCODE,
            "A source or include file that an earlier PROPATH entry hides.",
        )),
        FnRule::over_project(RuleMeta::new(
            BL002,
            "orphan-rcode",
            groups::RCODE,
            "R-code with no source.",
        )),
        FnRule::over_project(RuleMeta::new(
            BL003,
            "stale-rcode",
            groups::RCODE,
            "R-code older than its source or an include.",
        )),
    ];
    RULES
}

/// A warning on line 1 of the file `file`.
fn on_file(code: &'static str, message: String, file: FileId, help: &str) -> Diagnostic {
    let start = FileSpan::from((file, Span { start: 0, end: 0 }));
    let mut diagnostic = Diagnostic::warning(code, message, start);
    diagnostic.help = Some(help.to_string());
    diagnostic
}

/// BL001 on the hidden file. `by` is the file that the PROPATH finds.
pub fn shadowed_file(file: FileId, by: &str) -> Diagnostic {
    on_file(
        BL001,
        format!("hidden on the PROPATH by `{by}`"),
        file,
        "a RUN or an include of this name finds the earlier file",
    )
}

/// BL002 on the r-code.
pub fn orphan_rcode(file: FileId) -> Diagnostic {
    on_file(
        BL002,
        "r-code with no source beside it or on the PROPATH".to_string(),
        file,
        "`oxabl clean` lists it; name a directory of delivered r-code in \
         `[workspace.sources].rcode_only`",
    )
}

/// BL003 on the r-code. `input` is the newer file.
pub fn stale_rcode(file: FileId, input: &str) -> Diagnostic {
    on_file(
        BL003,
        format!("r-code older than `{input}`"),
        file,
        "compile the source again; a checkout sets the times of its files, \
         so they can be wrong",
    )
}
