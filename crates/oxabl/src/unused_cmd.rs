//! `oxabl unused`: the routines and members that nothing in the workspace
//! calls (`docs/design/references.md`, "Members that nothing calls").
//!
//! The search is the language server's find references, over a session in this
//! process that reads the disk: `oxabl_daemon::tools::unused_members`.

use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_daemon::tools::{UnusedMember, UnusedQuery, UnusedReport};
use oxabl_pipeline::PipelineConfig;
use serde_json::json;

#[derive(clap::Args)]
pub(crate) struct UnusedArgs {
    /// The files whose routines and members to report (default: every file of
    /// the workspace).
    files: Vec<PathBuf>,
    /// Workspace root. Defaults to the directory of the nearest `oxabl.toml`
    /// above the first file, else above the current directory.
    #[arg(long)]
    root: Option<PathBuf>,
    /// Output JSON.
    #[arg(long)]
    json: bool,
}

pub(crate) fn run(args: &UnusedArgs) -> ExitCode {
    match report(args) {
        Ok((root, found)) => {
            if args.json {
                println!("{}", as_json(&root, &found));
            } else {
                print_text(&root, &found);
            }
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("error: {message}");
            ExitCode::from(2)
        }
    }
}

fn report(args: &UnusedArgs) -> Result<(PathBuf, UnusedReport), String> {
    let mut files = Vec::with_capacity(args.files.len());
    for file in &args.files {
        if !file.is_file() {
            return Err(format!("{} is not a file", file.display()));
        }
        files.push(
            oxabl_common::canonical_path(file)
                .map_err(|error| format!("cannot read {}: {error}", file.display()))?,
        );
    }
    let root = root_of(args.root.as_deref(), files.first().map(PathBuf::as_path))?;
    let (_, warnings) = PipelineConfig::resolve(&root, &Default::default());
    if let Some(message) = crate::config_error(&warnings) {
        return Err(message.to_string());
    }
    let host = oxabl_daemon::SessionHost::new();
    let found = oxabl_daemon::tools::unused_members(&host, &root, &UnusedQuery { files })?;
    Ok((root, found))
}

fn root_of(asked: Option<&Path>, file: Option<&Path>) -> Result<PathBuf, String> {
    let canonical = |path: &Path| {
        oxabl_common::canonical_path(path)
            .map_err(|error| format!("cannot read the workspace root: {error}"))
    };
    if let Some(root) = asked {
        return canonical(root);
    }
    let start = match file.and_then(Path::parent) {
        Some(parent) => parent.to_path_buf(),
        None => canonical(Path::new("."))?,
    };
    let configured = start
        .ancestors()
        .find(|dir| dir.join("oxabl.toml").is_file());
    Ok(configured.unwrap_or(&start).to_path_buf())
}

fn shown(root: &Path, path: &Path) -> String {
    oxabl_workspace::relative_glob_path(root, path)
}

/// `Class.member`, or the name of a routine.
fn qualified(member: &UnusedMember) -> String {
    match &member.class {
        Some(class) => format!("{class}.{}", member.name),
        None => member.name.clone(),
    }
}

fn print_text(root: &Path, found: &UnusedReport) {
    for warning in &found.warnings {
        eprintln!("warning: {warning}");
    }
    let mut incomplete = 0;
    for member in &found.members {
        let answer = if member.reasons.is_empty() {
            "nothing calls it"
        } else {
            incomplete += 1;
            "nothing calls it, but the answer is incomplete"
        };
        println!(
            "{}:{}:{}: {} {}: {answer}",
            shown(root, &member.path),
            member.line,
            member.column,
            member.kind.as_str(),
            qualified(member)
        );
        for reason in &member.reasons {
            println!("    {reason}");
        }
    }
    for (path, reason) in &found.not_analysed {
        println!("{}: not analysed: {reason}", shown(root, path));
    }
    println!(
        "{} routine(s) and member(s): nothing calls {}, and {incomplete} more with an incomplete \
         answer. {} left out as entry points.",
        found.declared,
        found.members.len() - incomplete,
        found.entry_points
    );
    for note in &found.notes {
        println!("note: {note}");
    }
}

fn as_json(root: &Path, found: &UnusedReport) -> serde_json::Value {
    let members: Vec<serde_json::Value> = found
        .members
        .iter()
        .map(|member| {
            json!({
                "path": shown(root, &member.path),
                "line": member.line,
                "column": member.column,
                "kind": member.kind.as_str(),
                "class": member.class,
                "name": member.name,
                "answer": if member.reasons.is_empty() { "uncalled" } else { "incomplete" },
                "reasons": member.reasons,
            })
        })
        .collect();
    let not_analysed: Vec<serde_json::Value> = found
        .not_analysed
        .iter()
        .map(|(path, reason)| json!({"path": shown(root, path), "reason": reason}))
        .collect();
    let unread_files = found
        .unread_files
        .as_ref()
        .map(|unread| json!({"count": unread.count, "first": shown(root, &unread.first)}));
    json!({
        "members": members,
        "declared": found.declared,
        "entry_points": found.entry_points,
        "searched_files": found.searched_files,
        "analyses": found.analyses,
        "not_analysed": not_analysed,
        "notes": found.notes,
        "unread_files": unread_files,
        "warnings": found.warnings,
    })
}
