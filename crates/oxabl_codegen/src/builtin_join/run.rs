//! The command `builtin-catalog-table`: join the committed reflected catalog and the crawl, and
//! write the blob that `oxabl_semantic` includes and the join report.

use std::fs;
use std::path::{Path, PathBuf};

use super::build;

/// The committed inputs and outputs, relative to the workspace root.
pub const REFLECTED_PATH: &str = "resources/progress_builtin_reflected.json";
pub const CRAWL_PATH: &str = "resources/progress_builtin_classes.json";
pub const BLOB_PATH: &str = "crates/oxabl_semantic/src/builtin_catalog.bin";
pub const REPORT_PATH: &str = "resources/progress_builtin_join.txt";

fn workspace_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
}

/// `builtin-catalog-table [--reflected FILE] [--crawl FILE] [--blob FILE] [--report FILE]`. A
/// relative path is relative to the workspace root. A join that fails writes no file.
pub fn run_builtin_catalog_table(args: &[String]) -> Result<(), String> {
    let root = workspace_root();
    let mut paths =
        [REFLECTED_PATH, CRAWL_PATH, BLOB_PATH, REPORT_PATH].map(|path| root.join(path));
    let mut rest = args.iter();
    while let Some(option) = rest.next() {
        let slot = match option.as_str() {
            "--reflected" => 0,
            "--crawl" => 1,
            "--blob" => 2,
            "--report" => 3,
            other => return Err(format!("unknown option `{other}`")),
        };
        let value = rest
            .next()
            .ok_or_else(|| format!("`{option}` needs a value"))?;
        paths[slot] = root.join(value);
    }
    let [reflected, crawl, blob, report] = paths;
    let read = |path: &Path| {
        fs::read_to_string(path).map_err(|why| format!("reading {}: {why}", path.display()))
    };
    let built = build(&read(&reflected)?, &read(&crawl)?).map_err(|why| why.to_string())?;
    fs::write(&blob, &built.bytes).map_err(|why| format!("writing {}: {why}", blob.display()))?;
    fs::write(&report, built.report.text())
        .map_err(|why| format!("writing {}: {why}", report.display()))?;
    eprintln!(
        "wrote {} ({} bytes) and {}",
        blob.display(),
        built.bytes.len(),
        report.display()
    );
    Ok(())
}
