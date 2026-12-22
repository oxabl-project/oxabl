//! `oxabl clean`: the command line of [`oxabl_build::clean`].

use std::io::Write as _;
use std::path::Path;
use std::process::ExitCode;

use oxabl_build::clean::{self, Candidate, Listing, Removal, Why};
use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_pipeline::{ConfigOverrides, resolve_from_config};
use oxabl_workspace::dlc_sources_from_environment;
use serde_json::{Value, json};

use crate::build_cmd::overlay_file;

pub(crate) struct Options<'a> {
    pub stale: bool,
    pub remove: bool,
    pub root: Option<&'a Path>,
    pub config_overlay: Option<&'a Path>,
    pub json: bool,
}

pub(crate) fn run(options: Options<'_>) -> ExitCode {
    match report(&options) {
        Ok((text, code)) => {
            // A closed pipe is the reader's choice, not an error.
            drop(std::io::stdout().write_all(text.as_bytes()));
            code
        }
        Err(error) => {
            eprintln!("error: {error}");
            ExitCode::from(error.exit_code())
        }
    }
}

fn report(options: &Options<'_>) -> Result<(String, ExitCode), BuildError> {
    let dlc = dlc_sources_from_environment();
    let overlay = overlay_file(options.config_overlay);
    let workspace = BuildWorkspace::open_with(options.root, overlay.as_ref(), dlc.as_deref())?;
    let overrides = ConfigOverrides::from_environment();
    // The configuration of the build, with the overlay: a source that only the
    // overlay names keeps its r-code.
    let (config, warnings) =
        resolve_from_config(&workspace.config, &workspace.settings.root, &overrides);
    if let Some(message) = super::config_error(&warnings) {
        return Err(BuildError::Usage(message.to_string()));
    }
    if !options.remove {
        let listing = clean::list(&workspace, &config, options.stale)?;
        let text = match options.json {
            true => format!("{}\n", listing_json(&listing, options.stale)),
            false => listing_text(&listing),
        };
        return Ok((text, ExitCode::SUCCESS));
    }
    let removal = clean::remove(&workspace, &config)?;
    let code = match removal.failed.is_empty() {
        true => ExitCode::SUCCESS,
        false => ExitCode::from(3),
    };
    let text = match options.json {
        true => format!("{}\n", removal_json(&removal)),
        false => removal_text(&removal),
    };
    Ok((text, code))
}

fn note(why: &Why) -> String {
    match why {
        Why::Orphan => String::new(),
        Why::Stale(input) => format!(" (older than {input})"),
    }
}

fn listing_text(listing: &Listing) -> String {
    let mut text = String::new();
    for Candidate { path, why } in &listing.candidates {
        text += &format!("{}  {path}{}\n", why.as_str(), note(why));
    }
    for (path, reason) in &listing.not_judged {
        text += &format!("not judged  {path} ({reason})\n");
    }
    text += &format!(
        "{} to remove, {} not judged\n",
        listing.candidates.len(),
        listing.not_judged.len()
    );
    if !listing.candidates.is_empty() {
        text += "`oxabl clean --remove` removes the files of this list\n";
    }
    text
}

fn removal_text(removal: &Removal) -> String {
    let mut text = String::new();
    for path in &removal.removed {
        text += &format!("removed  {path}\n");
    }
    for (path, why) in &removal.kept {
        text += &format!("kept  {path} ({why})\n");
    }
    for (path, error) in &removal.failed {
        text += &format!("failed  {path}: {error}\n");
    }
    for Candidate { path, why } in &removal.new {
        text += &format!("not in the list  {path} ({})\n", why.as_str());
    }
    text += &format!(
        "{} removed, {} kept\n",
        removal.removed.len(),
        removal.kept.len() + removal.failed.len()
    );
    text
}

fn candidate_json(candidate: &Candidate) -> Value {
    let mut value = json!({ "path": candidate.path, "reason": candidate.why.as_str() });
    if let Why::Stale(input) = &candidate.why {
        value["input"] = json!(input);
    }
    value
}

fn listing_json(listing: &Listing, stale: bool) -> Value {
    let candidates: Vec<Value> = listing.candidates.iter().map(candidate_json).collect();
    let not_judged: Vec<Value> = listing
        .not_judged
        .iter()
        .map(|(path, reason)| json!({ "path": path, "reason": reason }))
        .collect();
    json!({
        "version": 1,
        "stale": stale,
        "candidates": candidates,
        "not_judged": not_judged,
    })
}

fn removal_json(removal: &Removal) -> Value {
    let pairs = |rows: &[(String, &str)]| -> Vec<Value> {
        rows.iter()
            .map(|(path, why)| json!({ "path": path, "reason": why }))
            .collect()
    };
    let failed: Vec<Value> = removal
        .failed
        .iter()
        .map(|(path, error)| json!({ "path": path, "error": error }))
        .collect();
    let new: Vec<Value> = removal.new.iter().map(candidate_json).collect();
    json!({
        "version": 1,
        "removed": removal.removed,
        "kept": pairs(&removal.kept),
        "failed": failed,
        "new": new,
    })
}
