use super::Kept;
use super::decide::Plan;
use super::reasons::{Reason, list};

fn thousands(count: usize) -> String {
    let digits = count.to_string();
    let mut out = String::new();
    for (i, digit) in digits.chars().enumerate() {
        if i > 0 && (digits.len() - i).is_multiple_of(3) {
            out.push(',');
        }
        out.push(digit);
    }
    out
}

/// The unit path as the plan shows it: a unit that compiles from its own
/// directory says so.
fn shown(plan: &Plan, path: &str) -> String {
    match plan.compiles_from_own_directory(path) {
        true => format!("{path} (own directory)"),
        false => path.to_string(),
    }
}

/// The plan as text: one line for each unit in the rebuild set, sorted by path
/// (and, with `all`, one for each other unit), then a summary line.
pub fn render(plan: &Plan, committed: bool, all: bool) -> String {
    let mut lines: Vec<(&str, &str, String)> = plan
        .rebuild
        .iter()
        .map(|entry| {
            let mut reason_text = entry
                .reasons
                .first()
                .map_or_else(String::new, |r| r.describe());
            // A named file is the answer to `--files` and `--since`, so it
            // stays visible behind a leading `new` or `failed`.
            let leading = matches!(entry.reasons.first(), Some(Reason::New | Reason::Failed));
            let later = entry.reasons.iter().skip(1).filter(|r| {
                matches!(r, Reason::Unkeyable(_)) || (leading && matches!(r, Reason::Named(_)))
            });
            for reason in later {
                reason_text.push_str(&format!("; {}", reason.describe()));
            }
            ("rebuild", entry.path.as_str(), reason_text)
        })
        .collect();
    lines.extend(
        plan.skipped
            .iter()
            .zip(&plan.skip_reasons)
            .map(|(path, reason)| ("skip", path.as_str(), reason.clone())),
    );
    if all {
        lines.extend(plan.unchanged.iter().map(|path| {
            let reason = plan.kept.get(path).map_or_else(String::new, kept_reason);
            ("unchanged", path.as_str(), reason)
        }));
    }
    lines.sort_by(|a, b| a.1.cmp(b.1));
    let lines: Vec<(&str, String, &String)> = lines
        .iter()
        .map(|(action, path, reason)| (*action, shown(plan, path), reason))
        .collect();
    let width = lines
        .iter()
        .map(|(_, path, _)| path.len())
        .max()
        .unwrap_or(0);
    let mut out = String::new();
    for (action, path, reason) in &lines {
        if reason.is_empty() {
            out.push_str(&format!("{action:<9}  {path}\n"));
        } else {
            out.push_str(&format!("{action:<9}  {path:<width$}  {reason}\n"));
        }
    }
    for path in &plan.unknown {
        out.push_str(&format!("unknown    {path}  unknown-file\n"));
    }
    let unkeyable = plan
        .rebuild
        .iter()
        .filter(|entry| {
            entry
                .reasons
                .iter()
                .any(|r| matches!(r, Reason::Unkeyable(_)))
        })
        .count();
    let unkeyable = match unkeyable {
        0 => String::new(),
        count => format!(" ({} unkeyable)", thousands(count)),
    };
    out.push_str(&format!(
        "{} to rebuild{unkeyable}, {} unchanged",
        thousands(plan.rebuild.len()),
        thousands(plan.unchanged.len()),
    ));
    push_kept(&mut out, plan);
    if !plan.skipped.is_empty() {
        out.push_str(&format!(", {} skipped", thousands(plan.skipped.len())));
    }
    if !plan.removed.is_empty() {
        out.push_str(&format!(", {} removed", thousands(plan.removed.len())));
    }
    out.push_str(&format!(", store generation {}", plan.generation));
    if let Some(stored) = &plan.stored_environment {
        out.push_str(&format!(", environment from build at {}", stored.at));
    }
    if let Some(keys) = &plan.keys {
        let reasons = [&keys.keyed.class_key_reason, &keys.keyed.schema_key_reason];
        for reason in reasons.into_iter().flatten() {
            out.push_str(&format!(", {reason}"));
        }
    }
    if !committed {
        out.push_str(" (not committed)");
    }
    out.push('\n');
    out
}

fn kept_reason(kept: &Kept) -> String {
    let mut parts = Vec::with_capacity(2);
    if !kept.classes.is_empty() {
        parts.push(format!("same class signature: {}", list(&kept.classes)));
    }
    if kept.schema {
        parts.push("same part of the schema".to_string());
    }
    parts.join("; ")
}

/// How many of the unchanged units have something behind their key that changed.
fn push_kept(out: &mut String, plan: &Plan) {
    let classes = plan.kept.values().filter(|kept| !kept.classes.is_empty());
    let schema = plan.kept.values().filter(|kept| kept.schema);
    for (count, what) in [
        (
            classes.count(),
            "with a changed class of the same signature",
        ),
        (schema.count(), "with the same part of a changed schema"),
    ] {
        if count > 0 {
            out.push_str(&format!(" ({} {what})", thousands(count)));
        }
    }
}
