//! `[workspace.schema.classes]` through `oxabl check` and `oxabl db classify`.
//! All input is synthetic.

use std::fs;
use std::process::{Command, Output};

use tempfile::TempDir;

const SCHEMA: &str = "ADD TABLE \"AppUser\"\n\n\
    ADD FIELD \"UserName\" OF \"AppUser\" AS character\n\n\
    ADD FIELD \"Password\" OF \"AppUser\" AS character\n\n\
    ADD FIELD \"PasswordRequired\" OF \"AppUser\" AS logical\n\n\
    ADD FIELD \"PasswordLabel\" OF \"AppUser\" AS character\n\n\
    ADD TABLE \"Customer\"\n\n\
    ADD FIELD \"EmailAddr\" OF \"Customer\" AS character\n\n\
    ADD FIELD \"CreditCardNo\" OF \"Customer\" AS character\n\n\
    ADD FIELD \"RefText\" OF \"Customer\" AS character\n  \
    DESCRIPTION \"The social security number of the owner\"\n\n\
    ADD FIELD \"Balance\" OF \"Customer\" AS decimal\n\n\
    ADD FIELD \"BankRoutingNumber\" OF \"Customer\" AS character\n\n\
    ADD FIELD \"RoutingStepCode\" OF \"Customer\" AS character\n\n\
    ADD FIELD \"EmailOptOut\" OF \"Customer\" AS logical\n\n.\n";

/// `schema` follows the `[workspace.schema]` header.
fn workspace(schema: &str, files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"p\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n{schema}\n"
        ),
    )
    .unwrap();
    fs::write(root.join("schema.df"), SCHEMA).unwrap();
    fs::write(
        root.join("a.p"),
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = 1.\nMESSAGE i.\n",
    )
    .unwrap();
    for (name, text) in files {
        fs::write(root.join(name), text).unwrap();
    }
    dir
}

fn oxabl(dir: &TempDir, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(args)
        .output()
        .unwrap()
}

/// The exit code and stderr of `oxabl check`.
fn check(dir: &TempDir) -> (i32, String) {
    let output = oxabl(dir, &["check", "--no-format", "a.p"]);
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    (output.status.code().unwrap(), stderr)
}

#[test]
fn an_unknown_class_is_a_configuration_error_with_its_place() {
    let dir = workspace(
        "\n[workspace.schema.classes]\npersonal = [\"Customer.EmailAddr\"]",
        &[],
    );
    let (code, stderr) = check(&dir);
    assert_eq!(code, 2, "{stderr}");
    assert!(stderr.contains("unknown field `personal`"), "{stderr}");
    assert!(stderr.contains("line 8, column 1"), "{stderr}");
}

#[test]
fn an_unknown_class_of_a_classes_file_names_the_file_and_the_place() {
    let dir = workspace(
        "classes = \"classes.toml\"",
        &[("classes.toml", "pii = []\npersonal = []\n")],
    );
    let (code, stderr) = check(&dir);
    assert_eq!(code, 2, "{stderr}");
    assert!(stderr.contains("classes.toml"), "{stderr}");
    assert!(stderr.contains("line 2, column 1"), "{stderr}");
    assert!(stderr.contains("unknown key"), "{stderr}");
}

/// `classes` can name any file, so a message quotes nothing from it.
#[test]
fn a_broken_classes_file_gives_the_place_and_the_kind_and_none_of_its_text() {
    for (text, place, kind) in [
        ("zzkey = []\n", "line 1, column 1", "unknown key"),
        ("zzkey: zzvalue\n", "line 1", "not valid TOML"),
        (
            "pii = []\nsecret = \"zzvalue\"\n",
            "line 2",
            "list of field patterns",
        ),
        (
            "pii = []\nsecret = [17017]\n",
            "line 2",
            "list of field patterns",
        ),
        (
            "pii = [\"zzvalue\"]\npii = []\n",
            "line 2",
            "not valid TOML",
        ),
    ] {
        let dir = workspace("classes = \"classes.toml\"", &[("classes.toml", text)]);
        let (code, stderr) = check(&dir);
        assert_eq!(code, 2, "{text}: {stderr}");
        assert!(stderr.contains(place), "{text}: {stderr}");
        assert!(stderr.contains(kind), "{text}: {stderr}");
        for quoted in ["zzkey", "zzvalue", "17017"] {
            assert!(!stderr.contains(quoted), "{text}: {stderr}");
        }
    }
}

#[test]
fn a_classes_file_that_is_missing_is_a_configuration_error() {
    let dir = workspace("classes = \"classes.toml\"", &[]);
    let (code, stderr) = check(&dir);
    assert_eq!(code, 2, "{stderr}");
    assert!(stderr.contains("cannot use"), "{stderr}");
}

#[test]
fn a_pattern_that_matches_no_field_is_a_warning() {
    let dir = workspace(
        "\n[workspace.schema.classes]\n\
         pii = [\"customer.email*\", \"Customer.Fax\", \"Vendor.*\"]\n\
         credential = [\"*.password\", \"_User._Password\", \"Password\"]",
        &[],
    );
    let (code, stderr) = check(&dir);
    assert_eq!(code, 0, "{stderr}");
    let warnings: Vec<&str> = stderr
        .lines()
        .filter(|line| line.contains("[workspace.schema.classes]"))
        .collect();
    assert_eq!(warnings.len(), 3, "{stderr}");
    assert!(
        warnings[0].contains("`pii` pattern `Customer.Fax` matches no field"),
        "{stderr}"
    );
    assert!(
        warnings[1].contains("`Vendor.*` matches no field"),
        "{stderr}"
    );
    assert!(
        warnings[2].contains("ignoring") && warnings[2].contains("`Password`"),
        "{stderr}"
    );
}

#[test]
fn a_pattern_that_names_a_database_needs_a_schema_of_two_or_more() {
    let dir = workspace(
        "\n[workspace.schema.classes]\npii = [\"sports.Customer.EmailAddr\"]",
        &[],
    );
    let (code, stderr) = check(&dir);
    assert_eq!(code, 0, "{stderr}");
    assert!(
        stderr.contains(
            "ignoring `[workspace.schema.classes]` `pii` pattern `sports.Customer.EmailAddr`: \
             write the pattern as `Table.Field`, without the database"
        ),
        "{stderr}"
    );
}

#[test]
fn classify_suggests_from_names_and_descriptions_and_writes_nothing() {
    let dir = workspace("", &[]);
    let before = fs::read_to_string(dir.path().join("oxabl.toml")).unwrap();
    let output = oxabl(&dir, &["db", "classify"]);
    assert!(output.status.success(), "{output:?}");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "# Suggested from the names and descriptions of the fields. Check each one.\n\
         [workspace.schema.classes]\n\
         pii = [\n  \
         \"Customer.EmailAddr\",  # name\n  \
         \"Customer.RefText\",  # description\n\
         ]\n\
         financial = [\n  \
         \"Customer.CreditCardNo\",  # name\n  \
         \"Customer.BankRoutingNumber\",  # name\n\
         ]\n\
         credential = [\n  \
         \"AppUser.Password\",  # name\n\
         ]\n"
    );
    let after = fs::read_to_string(dir.path().join("oxabl.toml")).unwrap();
    assert_eq!(before, after);
}

#[test]
fn classify_leaves_out_what_the_configuration_classifies() {
    let dir = workspace(
        "classes = \"classes.toml\"",
        &[(
            "classes.toml",
            "pii = [\"Customer.*\"]\ncredential = [\"AppUser.Password\"]\n",
        )],
    );
    let output = oxabl(&dir, &["db", "classify"]);
    assert!(output.status.success(), "{output:?}");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(!stdout.contains("pii"), "{stdout}");
    assert!(!stdout.contains("Password"), "{stdout}");
    assert!(stdout.contains("Customer.CreditCardNo"), "{stdout}");
}
