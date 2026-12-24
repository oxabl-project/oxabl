//! The corpora and the commands of `compare-binaries`.

use super::{Case, Runner, Setup, copy_file, create_dir};
use crate::pgo::{remove_dir, run_checked, tool_binary};
use std::collections::BTreeSet;
use std::fs;
use std::path::Path;
use std::process::{Command, Stdio};

const PRESETS: [&str; 2] = ["ci", "medium"];
/// Findings in the hot includes of the workspaces with findings, as in the training of
/// `build-pgo`.
const INCLUDE_FINDINGS: &str = "100";
const ABL_EXTENSIONS: [&str; 5] = ["p", "w", "cls", "i", "df"];
/// The schema that the programs of the fixtures corpus are checked against.
const FIXTURE_SCHEMA: &str = "crates/oxabl_effects/tests/fixtures/schema.df";

const CLEAN: &[i32] = &[0];
const FINDINGS: &[i32] = &[1];
/// Fixtures hold broken programs on purpose.
const ANY_RESULT: &[i32] = &[0, 1];

/// Generate the corpora below `out` and give every case.
pub(super) fn all(root: &Path, out: &Path) -> Result<Vec<Case>, String> {
    let tools = out.join("target-tools");
    let generator = tool_binary(root, &tools, "oxabl_bench", Some("gen-workspace"))?;
    let fake_avm = tool_binary(root, &tools, "oxabl_fake_avm", None)?;
    let corpus = out.join("corpus");
    remove_dir(&corpus)?;
    create_dir(&corpus)?;
    let mut cases = Vec::new();
    for preset in PRESETS {
        for findings in [false, true] {
            let name = if findings {
                format!("{preset}-findings")
            } else {
                preset.to_owned()
            };
            let directory = corpus.join(&name);
            generate(&generator, preset, findings, &directory)?;
            workspace_cases(&mut cases, &name, &directory, findings, &fake_avm);
            if preset == "ci" && !findings {
                cases.push(Case {
                    name: format!("{name}: lsp session"),
                    template: directory,
                    setup: Setup::Nothing,
                    runner: Runner::Lsp(root.join("scripts/bench/pgo-train-lsp.py")),
                    statuses: CLEAN.to_vec(),
                });
            }
        }
    }
    let fixtures = corpus.join("fixtures");
    let files = copy_fixtures(root, &fixtures)?;
    fixture_cases(&mut cases, &fixtures, &files);
    Ok(cases)
}

fn generate(generator: &Path, preset: &str, findings: bool, to: &Path) -> Result<(), String> {
    let mut command = Command::new(generator);
    command.args(["--preset", preset]);
    if findings {
        command.args(["--include-findings", INCLUDE_FINDINGS]);
    }
    command.arg(to).stdout(Stdio::null());
    run_checked(&mut command, &format!("gen-workspace {}", to.display()))
}

fn push(
    cases: &mut Vec<Case>,
    corpus: &str,
    template: &Path,
    setup: Setup,
    args: &[&str],
    statuses: &[i32],
) {
    let strict = if matches!(setup, Setup::Strict) {
        " (strict)"
    } else {
        ""
    };
    cases.push(Case {
        name: format!("{corpus}: {}{strict}", args.join(" ")),
        template: template.to_owned(),
        setup,
        runner: Runner::Oxabl(args.iter().map(|arg| (*arg).to_owned()).collect()),
        statuses: statuses.to_vec(),
    });
}

/// `check`, default and `strict`, as text and JSON, with one thread and with all of them.
fn check_cases(
    cases: &mut Vec<Case>,
    corpus: &str,
    template: &Path,
    target: &[&str],
    statuses: [&[i32]; 2],
) {
    let [plain, strict] = statuses;
    for (setup, statuses) in [(Setup::Nothing, plain), (Setup::Strict, strict)] {
        for json in [&[][..], &["--json"][..]] {
            for jobs in [&["-j", "1"][..], &[][..]] {
                let args = [&["check"], json, jobs, target].concat();
                push(cases, corpus, template, setup.clone(), &args, statuses);
            }
        }
    }
}

/// `format`, `effects` and `doc` on a directory.
fn read_cases(
    cases: &mut Vec<Case>,
    corpus: &str,
    template: &Path,
    target: &str,
    statuses: [&[i32]; 2],
) {
    let [format, read] = statuses;
    for jobs in [&["-j", "1"][..], &[][..]] {
        let checked = [&["format", "--check"][..], jobs, &[target]].concat();
        push(cases, corpus, template, Setup::Nothing, &checked, format);
        let written = [&["format"][..], jobs, &[target]].concat();
        push(cases, corpus, template, Setup::Nothing, &written, format);
    }
    for report in ["--index-report", "--relations"] {
        for json in [&[][..], &["--json"][..]] {
            let args = [&["effects", report][..], json, &[target]].concat();
            push(cases, corpus, template, Setup::Nothing, &args, read);
        }
    }
    let doc = ["doc", "--json", target];
    push(cases, corpus, template, Setup::Nothing, &doc, read);
}

fn workspace_cases(
    cases: &mut Vec<Case>,
    corpus: &str,
    template: &Path,
    findings: bool,
    fake_avm: &Path,
) {
    let shown = if findings { FINDINGS } else { CLEAN };
    // The findings of the includes are shown only with --include-findings, and `strict` reports
    // on the clean workspaces too.
    let hidden = [ANY_RESULT, ANY_RESULT];
    check_cases(cases, corpus, template, &["src"], hidden);
    let with_findings = ["--include-findings", "src"];
    check_cases(cases, corpus, template, &with_findings, [shown, ANY_RESULT]);
    read_cases(cases, corpus, template, "src", [ANY_RESULT, ANY_RESULT]);
    let builds: [&[&str]; 4] = [
        &["build", "--plan", "--json", "--all"],
        &["build", "--plan", "--probe", "--json", "--all"],
        &["build", "--report", "report.json"],
        &["build", "--events"],
    ];
    for args in builds {
        let setup = Setup::Build(fake_avm.to_owned());
        push(cases, corpus, template, setup, args, CLEAN);
    }
}

fn fixture_cases(cases: &mut Vec<Case>, template: &Path, files: &[String]) {
    check_cases(
        cases,
        "fixtures",
        template,
        &["."],
        [ANY_RESULT, ANY_RESULT],
    );
    read_cases(cases, "fixtures", template, ".", [ANY_RESULT, ANY_RESULT]);
    let schemas: BTreeSet<&str> = files
        .iter()
        .map(String::as_str)
        .filter(|path| path.ends_with(".df"))
        .collect();
    for schema in &schemas {
        for setup in [Setup::Nothing, Setup::Strict] {
            push(
                cases,
                "fixtures",
                template,
                setup,
                &["check", schema],
                ANY_RESULT,
            );
        }
        // A delta that no directive can make is an error with exit 2.
        for format in ["text", "json", "df"] {
            let args = ["db", "diff", "--format", format, "empty.df", schema];
            push(
                cases,
                "fixtures",
                template,
                Setup::Nothing,
                &args,
                &[0, 1, 2],
            );
        }
    }
    for before in schemas.iter().filter(|path| path.ends_with("/a.df")) {
        let after = format!("{}b.df", before.trim_end_matches("a.df"));
        if schemas.contains(after.as_str()) {
            for format in ["text", "json", "df"] {
                let args = ["db", "diff", "--format", format, before, &after];
                push(
                    cases,
                    "fixtures",
                    template,
                    Setup::Nothing,
                    &args,
                    &[0, 1, 2],
                );
            }
        }
    }
}

/// Copy every tracked `.p`, `.w`, `.cls`, `.i` and `.df` file of the checkout to `to`, with an
/// `oxabl.toml` for them, and give their paths.
fn copy_fixtures(root: &Path, to: &Path) -> Result<Vec<String>, String> {
    let output = Command::new("git")
        .current_dir(root)
        .args(["ls-files", "-z"])
        .output()
        .map_err(|error| format!("cannot run git ls-files: {error}"))?;
    if !output.status.success() {
        return Err(format!("git ls-files: {}", output.status));
    }
    let listed = String::from_utf8_lossy(&output.stdout).into_owned();
    let files: Vec<String> = listed
        .split_terminator('\0')
        .filter(|path| is_abl(path))
        .map(str::to_owned)
        .collect();
    if files.is_empty() {
        return Err("the checkout has no ABL file".to_owned());
    }
    let mut include_paths = BTreeSet::from([".".to_owned()]);
    for file in &files {
        let target = to.join(file);
        let parent = target.parent().unwrap_or(to);
        create_dir(parent)?;
        copy_file(&root.join(file), &target)?;
        if let Some((directory, _)) = file.rsplit_once('/')
            && file.ends_with(".i")
        {
            include_paths.insert(directory.to_owned());
        }
    }
    let quoted: Vec<String> = include_paths
        .iter()
        .map(|path| format!("{path:?}"))
        .collect();
    let config = format!(
        "[workspace]\nname = \"fixtures\"\n\n[workspace.sources]\ninclude_paths = [{}]\n\n\
         [workspace.schema]\nfiles = [{FIXTURE_SCHEMA:?}]\n",
        quoted.join(", ")
    );
    for (name, text) in [("oxabl.toml", config.as_str()), ("empty.df", "")] {
        fs::write(to.join(name), text).map_err(|error| format!("cannot write {name}: {error}"))?;
    }
    Ok(files)
}

fn is_abl(path: &str) -> bool {
    Path::new(path)
        .extension()
        .and_then(|extension| extension.to_str())
        .is_some_and(|extension| {
            ABL_EXTENSIONS
                .iter()
                .any(|known| extension.eq_ignore_ascii_case(known))
        })
}
