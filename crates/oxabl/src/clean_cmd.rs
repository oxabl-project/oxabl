//! `oxabl clean`: the command line of [`oxabl_build::clean`].

use std::io::Write as _;
use std::path::Path;
use std::process::ExitCode;

use oxabl_build::clean::{self, Candidate, Listing, Why};
use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_pipeline::{ConfigOverrides, PipelineConfig};
use oxabl_workspace::dlc_sources_from_environment;
use serde_json::{Value, json};

pub(crate) struct Options<'a> {
    pub stale: bool,
    pub root: Option<&'a Path>,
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
    let workspace = BuildWorkspace::open_with(options.root, None, dlc.as_deref())?;
    let overrides = ConfigOverrides::from_environment();
    let (config, warnings) = PipelineConfig::resolve(&workspace.settings.root, &overrides);
    if let Some(message) = super::config_error(&warnings) {
        return Err(BuildError::Usage(message.to_string()));
    }
    let listing = clean::list(&workspace, &config, options.stale)?;
    let text = match options.json {
        true => format!("{}\n", listing_json(&listing, options.stale)),
        false => listing_text(&listing),
    };
    Ok((text, ExitCode::SUCCESS))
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
