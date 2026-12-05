//! The command text of `UNIX`, `DOS`, `OS-COMMAND` and `THROUGH` reaches the
//! shell as written, so `oxabl format` and `oxabl fix` never respell it. Only the
//! statement keyword, its options and a `VALUE(...)` argument take the style's
//! case. Fixtures are synthetic ABL.

use std::fs;
use std::process::Command;

use tempfile::TempDir;

/// `program` after the command, under a `[workspace.style]` of `style`. `args`
/// is `format` or the flags of `fix`.
#[track_caller]
fn run(style: &str, args: &[&str], program: &str) -> String {
    let dir = TempDir::new().unwrap();
    fs::write(
        dir.path().join("oxabl.toml"),
        format!("[workspace]\nname = \"t\"\n\n[workspace.style]\n{style}\n"),
    )
    .unwrap();
    let file = dir.path().join("a.p");
    fs::write(&file, program).unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(args)
        .arg("--stdout")
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    String::from_utf8(out.stdout).unwrap()
}

/// Each way to respell a keyword: the formatter's pass and the keyword fix.
const COMMANDS: [&[&str]; 3] = [
    &["format"],
    &["fix", "--keyword-case"],
    &["fix", "--keyword-case", "--expand-abbreviations"],
];

/// Statements as templates. A word inside `<<...>>` takes the case of the style;
/// every other word is command text, and keeps the case it is written in.
const TEMPLATES: [&str; 13] = [
    "<<unix>> silent ls -l input.txt.\n",
    "<<dos>> copy output.txt def.txt.\n",
    "<<os-command>> silent ls -l input.txt.\n",
    "<<os-command>> <<no-wait>> no-console cp def.txt int.txt.\n",
    "<<unix>> cp input.txt <<value>>(dir <<eq>> a) display.\n",
    "<<unix>> ls -l  a/b  x|y 2>&1 > out.txt.\n<<message>> \"x\".\n",
    "<<if>> <<true>> <<then>> <<unix>> rm def.txt. <<else>> <<message>> \"x\".\n",
    "<<input>> <<through>> ls -l input.txt echo.\n",
    "<<output>> <<through>> cat def.txt output.txt <<map>> ibm850.\n",
    "<<input-output>> <<stream>> s <<through>> grep def input unbuffered.\n",
    "<<input>> <<thru>> grep def x no-map.\n",
    "<<output>> <<through>> <<value>>(prog) def.txt.\n",
    "<<input>> <<through>> grep input def no-echo.\n",
];

/// The template with each marked word through `mark` and every other word
/// through `other`.
fn render(template: &str, mark: fn(&str) -> String, other: fn(&str) -> String) -> String {
    let mut out = String::new();
    for (i, part) in template.split("<<").enumerate() {
        match part.split_once(">>") {
            Some((word, rest)) if i > 0 => {
                out.push_str(&mark(word));
                out.push_str(&other(rest));
            }
            _ => out.push_str(&other(part)),
        }
    }
    out
}

fn upper(text: &str) -> String {
    text.to_ascii_uppercase()
}

fn lower(text: &str) -> String {
    text.to_ascii_lowercase()
}

/// A word that `keyword_case` does not change, and the keywords that it does.
#[test]
fn the_words_of_a_command_keep_their_spelling() {
    for args in COMMANDS {
        for template in TEMPLATES {
            // Command words in lower case, the style in upper case.
            let source = render(template, lower, lower);
            let expected = render(template, upper, lower);
            assert_eq!(
                run("keyword_case = \"Uppercase\"", args, &source),
                expected,
                "{args:?}"
            );
            // Command words in capitals, the style in lower case.
            let source = render(template, upper, upper);
            let expected = render(template, lower, upper);
            assert_eq!(
                run("keyword_case = \"Lowercase\"", args, &source),
                expected,
                "{args:?}"
            );
        }
    }
}

/// An abbreviation in the command text is a word of the command, not a keyword.
#[test]
fn an_abbreviation_in_a_command_is_not_expanded() {
    let source = "unix cp def.txt int.txt var disp term.\ninput through grep def init.\n";
    let out = run(
        "keyword_case = \"Preserve\"",
        &["fix", "--expand-abbreviations"],
        source,
    );
    assert_eq!(out, source);
    let out = run(
        "keyword_abbreviation = \"AbbreviateNothing\"",
        &["format"],
        source,
    );
    assert_eq!(out, source);
}

/// No pass changes the spacing or the punctuation of a command.
#[test]
fn the_spacing_of_a_command_is_kept() {
    let source = "unix  ls   -l  a/b  x|y   2>&1  >  out.txt.\ndos dir  /w   c:\\temp\\def.txt.\n";
    let out = run("keyword_case = \"Uppercase\"", &["format"], source);
    assert_eq!(
        out,
        "UNIX  ls   -l  a/b  x|y   2>&1  >  out.txt.\nDOS dir  /w   c:\\temp\\def.txt.\n"
    );
}
