//! `clients/vscode/scripts/release-vsix.sh` against a fake GitHub on a loopback port, with a
//! stand-in for the packaging script that records its calls, and `package-vsix.sh --expect-version`
//! with a stand-in for `pnpm`. The tests need no `vsce`, no `node_modules` and no network.

use crate::common;

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use common::fake_github::{ASSET, INSTALLED, Reply, Server, WINDOWS_ASSET};
use tempfile::TempDir;

const LINUX_BODY: &[u8] = b"linux binary";
const WINDOWS_BODY: &[u8] = b"windows zip";
const SCHEMA_ASSET: &str = "oxabl.schema.json";
const ALL_ASSETS: [&str; 5] = [
    ASSET,
    "oxabl-x86_64-unknown-linux-musl.sha256",
    WINDOWS_ASSET,
    "oxabl-x86_64-pc-windows-msvc.zip.sha256",
    SCHEMA_ASSET,
];

fn scripts_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../clients/vscode/scripts")
        .canonicalize()
        .unwrap()
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
}

/// Stands in for `package-vsix.sh`: one line in `$STUB_LOG` for each call (the arguments and the
/// content of `--binary`), and the files that the real script writes. `$STUB_UNIVERSAL` replaces
/// the `-universal` suffix of the universal VSIX.
const PACKAGER_STUB: &str = r#"#!/bin/sh
out=$1
shift
target=
binary=
for arg in "$@"; do
  case "$prev" in
    --target) target=$arg ;;
    --binary) binary=$arg ;;
  esac
  prev=$arg
done
[ -z "$binary" ] || [ -s "$binary" ] || { echo "stub: $binary is not a file" >&2; exit 1; }
echo "$* | ${binary:+$(cat "$binary")}" >>"$STUB_LOG"
name=oxabl-vscode-1.0.0-${target:-universal}.vsix
[ -n "$target" ] || name=oxabl-vscode-1.0.0${STUB_UNIVERSAL--universal}.vsix
echo vsix >"$out/$name"
echo digest >"$out/$name.sha256"
"#;

#[cfg(unix)]
struct Release {
    dir: TempDir,
    server: Server,
}

#[cfg(unix)]
impl Release {
    fn new() -> Release {
        let dir = TempDir::new().unwrap();
        std::fs::write(dir.path().join("packager.sh"), PACKAGER_STUB).unwrap();
        Release {
            dir,
            server: Server::start(),
        }
    }

    /// A final release of the crate version with both binaries.
    fn publish(&self) {
        self.publish_with(INSTALLED, false, false, &ALL_ASSETS, None, None);
    }

    fn publish_with(
        &self,
        version: &str,
        draft: bool,
        prerelease: bool,
        listed: &[&str],
        linux_digest: Option<&str>,
        windows_digest: Option<&str>,
    ) {
        self.server
            .release_asset(ASSET, version, LINUX_BODY, linux_digest);
        self.server
            .release_asset(WINDOWS_ASSET, version, WINDOWS_BODY, windows_digest);
        self.server.release_json(version, draft, prerelease, listed);
    }

    fn out(&self) -> PathBuf {
        self.dir.path().join("dist")
    }

    fn log(&self) -> Vec<String> {
        std::fs::read_to_string(self.dir.path().join("calls.log"))
            .unwrap_or_default()
            .lines()
            .map(str::to_string)
            .collect()
    }

    fn out_files(&self) -> Vec<String> {
        let mut names: Vec<String> = std::fs::read_dir(self.out())
            .map(|entries| {
                entries
                    .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
                    .collect()
            })
            .unwrap_or_default();
        names.sort();
        names
    }

    fn run(&self) -> Output {
        self.run_script(&scripts_dir().join("release-vsix.sh"))
    }

    fn run_script(&self, script: &Path) -> Output {
        self.run_script_with(script, &[])
    }

    fn run_script_with(&self, script: &Path, env: &[(&str, &str)]) -> Output {
        Command::new("bash")
            .arg(script)
            .arg(self.out())
            .env("OXABL_UPDATE_API_URL", self.server.url())
            .env(
                "OXABL_VSIX_PACKAGER",
                format!("sh {}", self.dir.path().join("packager.sh").display()),
            )
            .env("STUB_LOG", self.dir.path().join("calls.log"))
            .env("TMPDIR", self.dir.path())
            .env_remove("GH_TOKEN")
            .envs(env.iter().copied())
            .output()
            .unwrap()
    }

    /// The script fails, names `needle`, calls the packager never and leaves nothing behind.
    fn assert_refused(&self, output: &Output, needle: &str) {
        assert!(
            !output.status.success(),
            "the script passed:\n{}",
            text(&output.stdout)
        );
        assert!(
            text(&output.stderr).contains(needle),
            "stderr lacks {needle:?}:\n{}",
            text(&output.stderr)
        );
        assert_eq!(self.log(), Vec::<String>::new(), "the packager ran");
        assert_eq!(self.out_files(), Vec::<String>::new(), "files were left");
    }
}

#[cfg(unix)]
#[test]
fn a_complete_release_gives_four_vsixs_from_the_pinned_binaries() {
    let release = Release::new();
    release.publish();

    let output = release.run();

    assert!(output.status.success(), "{}", text(&output.stderr));
    let version = INSTALLED;
    let calls = release.log();
    assert_eq!(calls.len(), 4, "{calls:?}");
    let call = |index: usize, target: &str, asset: &str, body: &str, expect: bool| {
        let line = &calls[index];
        let (args, content) = line.split_once(" | ").unwrap();
        let words: Vec<&str> = args.split_whitespace().collect();
        assert_eq!(&words[0..2], ["--target", target], "{line}");
        assert_eq!(words[2], "--binary", "{line}");
        assert!(words[3].ends_with(&format!("/dl/{asset}")), "{line}");
        assert_eq!(words[4], "--sha256", "{line}");
        assert!(words[5].ends_with(&format!("/dl/{asset}.sha256")), "{line}");
        if expect {
            assert_eq!(&words[6..], ["--expect-version", version], "{line}");
        } else {
            assert_eq!(words.len(), 6, "no --expect-version for a zip: {line}");
        }
        assert_eq!(content, body, "{line}");
    };
    call(0, "linux-x64", ASSET, "linux binary", true);
    call(1, "alpine-x64", ASSET, "linux binary", true);
    call(2, "win32-x64", WINDOWS_ASSET, "windows zip", false);
    // The universal VSIX: no option, the output directory only.
    assert_eq!(
        calls[3]
            .split_once(" | ")
            .unwrap()
            .0
            .split_whitespace()
            .count(),
        0
    );
    assert_eq!(
        release.out_files(),
        [
            "oxabl-vscode-1.0.0-alpine-x64.vsix",
            "oxabl-vscode-1.0.0-alpine-x64.vsix.sha256",
            "oxabl-vscode-1.0.0-linux-x64.vsix",
            "oxabl-vscode-1.0.0-linux-x64.vsix.sha256",
            "oxabl-vscode-1.0.0-universal.vsix",
            "oxabl-vscode-1.0.0-universal.vsix.sha256",
            "oxabl-vscode-1.0.0-win32-x64.vsix",
            "oxabl-vscode-1.0.0-win32-x64.vsix.sha256",
        ]
    );
}

/// The self-update of extension 0.16.0 and older installs the release asset
/// `oxabl-vscode-<version>.vsix`. A release must never have one, so such a VSIX, or any name that
/// is not one of the four, stops the script and nothing reaches the output directory.
#[cfg(unix)]
#[test]
fn a_vsix_with_the_name_that_old_extensions_install_stops_the_script() {
    for (suffix, name) in [
        ("", "oxabl-vscode-1.0.0.vsix"),
        ("-darwin-arm64", "oxabl-vscode-1.0.0-darwin-arm64.vsix"),
    ] {
        let release = Release::new();
        release.publish();

        let output = release.run_script_with(
            &scripts_dir().join("release-vsix.sh"),
            &[("STUB_UNIVERSAL", suffix)],
        );

        assert!(!output.status.success(), "{}", text(&output.stdout));
        assert!(
            text(&output.stderr).contains(&format!("{name} is not oxabl-vscode-<version>-")),
            "{}",
            text(&output.stderr)
        );
        assert_eq!(release.out_files(), Vec::<String>::new(), "files were left");
    }
}

#[cfg(unix)]
#[test]
fn only_the_release_of_the_pinned_version_is_read() {
    let release = Release::new();
    release.publish();
    // A newer final release: the tag list now names it as the newest.
    release.publish_with("99.0.0", false, false, &ALL_ASSETS, None, None);

    let output = release.run();

    assert!(output.status.success(), "{}", text(&output.stderr));
    let requests = release.server.requests();
    let releases: Vec<&String> = requests
        .iter()
        .filter(|path| path.contains("/releases/"))
        .collect();
    assert_eq!(
        releases,
        [&format!(
            "/repos/oxabl-project/oxabl/releases/tags/oxabl-v{INSTALLED}"
        )]
    );
    assert!(
        requests.iter().all(|path| !path.contains("matching-refs")),
        "the newest tag was asked for: {requests:?}"
    );
}

#[cfg(unix)]
#[test]
fn a_wrong_digest_of_either_asset_stops_the_script() {
    for (asset, linux, windows) in [
        (ASSET, Some("0".repeat(64)), None),
        (WINDOWS_ASSET, None, Some("0".repeat(64))),
    ] {
        let release = Release::new();
        release.publish_with(
            INSTALLED,
            false,
            false,
            &ALL_ASSETS,
            linux.as_deref(),
            windows.as_deref(),
        );

        let output = release.run();

        release.assert_refused(&output, &format!("SHA-256 of {asset} "));
    }
}

#[cfg(unix)]
#[test]
fn a_checksum_file_for_another_name_stops_the_script() {
    let release = Release::new();
    release.publish();
    release.server.route(
        &format!("/dl/{WINDOWS_ASSET}.sha256"),
        Reply::Ok(format!("{}  other.zip\n", common::fake_github::hex(WINDOWS_BODY)).into_bytes()),
    );

    let output = release.run();

    release.assert_refused(&output, &format!("not {WINDOWS_ASSET}"));
}

#[cfg(unix)]
#[test]
fn a_missing_asset_stops_the_script_and_names_it() {
    for missing in ALL_ASSETS {
        let release = Release::new();
        let listed: Vec<&str> = ALL_ASSETS
            .iter()
            .copied()
            .filter(|name| *name != missing)
            .collect();
        release.publish_with(INSTALLED, false, false, &listed, None, None);

        let output = release.run();

        release.assert_refused(&output, &format!("has no asset {missing}\n"));
    }
}

#[cfg(unix)]
#[test]
fn a_draft_or_a_pre_release_stops_the_script() {
    for (draft, prerelease) in [(true, false), (false, true)] {
        let release = Release::new();
        release.publish_with(INSTALLED, draft, prerelease, &ALL_ASSETS, None, None);

        let output = release.run();

        release.assert_refused(&output, "final release");
    }
}

#[cfg(unix)]
#[test]
fn a_missing_release_stops_the_script() {
    let release = Release::new();

    let output = release.run();

    release.assert_refused(
        &output,
        &format!("cannot read the release oxabl-v{INSTALLED}"),
    );
}

/// The extension offers the schema of the release whose binary it carries.
#[cfg(unix)]
#[test]
fn a_schema_url_of_another_release_stops_the_script_before_any_request() {
    let release = Release::new();
    release.publish();
    let root = release.dir.path().join("checkout");
    let scripts = root.join("clients/vscode/scripts");
    std::fs::create_dir_all(&scripts).unwrap();
    std::fs::create_dir_all(root.join("crates/oxabl")).unwrap();
    std::fs::copy(
        scripts_dir().join("release-vsix.sh"),
        scripts.join("release-vsix.sh"),
    )
    .unwrap();
    std::fs::write(
        root.join("crates/oxabl/Cargo.toml"),
        format!("[package]\nname = \"oxabl\"\nversion = \"{INSTALLED}\"\n"),
    )
    .unwrap();
    let package = std::fs::read_to_string(scripts_dir().join("../package.json")).unwrap();
    let stale = package.replace(&format!("/oxabl-v{INSTALLED}/"), "/oxabl-v0.0.1/");
    assert_ne!(stale, package);
    std::fs::write(root.join("clients/vscode/package.json"), stale).unwrap();

    let output = release.run_script(&scripts.join("release-vsix.sh"));

    release.assert_refused(&output, "no tomlValidation url");
    assert_eq!(release.server.requests(), Vec::<String>::new());
}

#[cfg(unix)]
#[test]
fn a_version_that_is_not_plain_stops_the_script_before_any_request() {
    let release = Release::new();
    release.publish();
    // The script reads the crate manifest next to the checkout that holds it.
    let root = release.dir.path().join("checkout");
    let scripts = root.join("clients/vscode/scripts");
    std::fs::create_dir_all(&scripts).unwrap();
    std::fs::create_dir_all(root.join("crates/oxabl")).unwrap();
    std::fs::copy(
        scripts_dir().join("release-vsix.sh"),
        scripts.join("release-vsix.sh"),
    )
    .unwrap();
    std::fs::write(
        root.join("crates/oxabl/Cargo.toml"),
        "[package]\nname = \"oxabl\"\nversion = \"8.0.0-rc.1\"\n",
    )
    .unwrap();

    let output = release.run_script(&scripts.join("release-vsix.sh"));

    release.assert_refused(&output, "plain X.Y.Z");
    assert_eq!(release.server.requests(), Vec::<String>::new());
}

/// `package-vsix.sh` in a copy of the extension folder, with a `pnpm` that records its call and
/// fails with 42, so the run shows that the script got that far and builds nothing. With
/// `$PNPM_PASS` set, `pnpm install` and `pnpm run` pass and the run stops at `pnpm exec`, the call
/// of `vsce package`. A stand-in `node` says the version is 1.2.3.
#[cfg(unix)]
struct Packaging {
    dir: TempDir,
}

#[cfg(unix)]
impl Packaging {
    fn new() -> Packaging {
        let dir = TempDir::new().unwrap();
        let scripts = dir.path().join("ext/scripts");
        std::fs::create_dir_all(&scripts).unwrap();
        for name in ["package-vsix.sh", "zip-entries.mjs"] {
            std::fs::copy(scripts_dir().join(name), scripts.join(name)).unwrap();
        }
        let bin = dir.path().join("bin");
        std::fs::create_dir_all(&bin).unwrap();
        let pnpm = bin.join("pnpm");
        std::fs::write(
            &pnpm,
            "#!/bin/sh\necho \"pnpm $*\" >>\"$PNPM_LOG\"\ncase \"$1\" in\n  install) ls server >>\"$PNPM_LOG\" 2>/dev/null; [ -n \"$PNPM_PASS\" ] || exit 42 ;;\n  run) ;;\n  *) exit 42 ;;\nesac\n",
        )
        .unwrap();
        let node = bin.join("node");
        std::fs::write(&node, "#!/bin/sh\necho 1.2.3\n").unwrap();
        for file in [&pnpm, &node] {
            std::fs::set_permissions(file, std::os::unix::fs::PermissionsExt::from_mode(0o755))
                .unwrap();
        }
        Packaging { dir }
    }

    fn binary(&self, says: &str) -> PathBuf {
        let path = self.dir.path().join("oxabl-bin");
        std::fs::write(&path, format!("#!/bin/sh\necho '{says}'\n")).unwrap();
        path
    }

    fn pnpm_log(&self) -> String {
        std::fs::read_to_string(self.dir.path().join("pnpm.log")).unwrap_or_default()
    }

    fn run(&self, args: &[&str]) -> Output {
        self.run_with(args, &[])
    }

    fn run_with(&self, args: &[&str], env: &[(&str, &str)]) -> Output {
        let path = format!(
            "{}:{}",
            self.dir.path().join("bin").display(),
            std::env::var("PATH").unwrap()
        );
        Command::new("bash")
            .arg(self.dir.path().join("ext/scripts/package-vsix.sh"))
            .arg(self.dir.path().join("dist"))
            .args(args)
            .env("PATH", path)
            .env("PNPM_LOG", self.dir.path().join("pnpm.log"))
            .env_remove("PNPM_PASS")
            .envs(env.iter().copied())
            .output()
            .unwrap()
    }

    fn staged_dir_left(&self) -> bool {
        self.dir.path().join("ext/server").exists()
    }
}

#[cfg(unix)]
#[test]
fn a_binary_that_names_another_version_is_refused_before_the_build() {
    // A prefix of the version, a suffix and another name are all wrong.
    for says in [
        "oxabl 1.2.30",
        "oxabl 1.2.3-rc.1",
        "oxabl 1.2.4",
        "other 1.2.3",
    ] {
        for target in ["linux-x64", "alpine-x64"] {
            let packaging = Packaging::new();
            let binary = packaging.binary(says);

            let output = packaging.run(&[
                "--target",
                target,
                "--binary",
                binary.to_str().unwrap(),
                "--expect-version",
                "1.2.3",
            ]);

            assert_eq!(output.status.code(), Some(1), "{says} {target}");
            assert!(
                text(&output.stderr).contains("not \"oxabl 1.2.3\""),
                "{}",
                text(&output.stderr)
            );
            assert_eq!(packaging.pnpm_log(), "", "the build started for {says}");
            assert!(!packaging.staged_dir_left());
        }
    }
}

#[cfg(unix)]
#[test]
fn a_binary_that_fails_on_version_is_refused() {
    let packaging = Packaging::new();
    let binary = packaging.dir.path().join("oxabl-bin");
    std::fs::write(&binary, "#!/bin/sh\nexit 3\n").unwrap();

    let output = packaging.run(&[
        "--target",
        "linux-x64",
        "--binary",
        binary.to_str().unwrap(),
        "--expect-version",
        "1.2.3",
    ]);

    assert_eq!(output.status.code(), Some(1));
    assert!(
        text(&output.stderr).contains("failed on --version"),
        "{}",
        text(&output.stderr)
    );
    assert_eq!(packaging.pnpm_log(), "");
    assert!(!packaging.staged_dir_left());
}

#[cfg(unix)]
#[test]
fn the_exact_version_passes_for_linux_and_for_alpine_and_stages_the_binary() {
    for target in ["linux-x64", "alpine-x64"] {
        let packaging = Packaging::new();
        let binary = packaging.binary("oxabl 1.2.3");

        let output = packaging.run(&[
            "--target",
            target,
            "--binary",
            binary.to_str().unwrap(),
            "--expect-version",
            "1.2.3",
        ]);

        // The stand-in `pnpm` ends the run with 42: the version check was passed.
        assert_eq!(output.status.code(), Some(42), "{}", text(&output.stderr));
        // The staged folder holds the binary and nothing else.
        assert_eq!(
            packaging.pnpm_log(),
            "pnpm install --frozen-lockfile\noxabl\n",
            "{target}"
        );
        assert!(!packaging.staged_dir_left());
    }
}

#[cfg(unix)]
#[test]
fn an_expected_version_is_refused_where_it_cannot_be_checked() {
    let packaging = Packaging::new();
    let binary = packaging.binary("oxabl 1.2.3");
    let binary = binary.to_str().unwrap();

    for args in [
        vec![
            "--target",
            "win32-x64",
            "--binary",
            binary,
            "--expect-version",
            "1.2.3",
        ],
        vec!["--expect-version", "1.2.3"],
        vec![
            "--target",
            "linux-x64",
            "--binary",
            binary,
            "--expect-version",
            "1.2",
        ],
    ] {
        let output = packaging.run(&args);

        assert_eq!(output.status.code(), Some(2), "{args:?}");
        assert_eq!(packaging.pnpm_log(), "");
    }
}

/// The universal VSIX is `oxabl-vscode-<version>-universal.vsix` and a platform VSIX
/// `oxabl-vscode-<version>-<target>.vsix`: never `oxabl-vscode-<version>.vsix`, the asset that the
/// self-update of extension 0.16.0 and older installs.
#[cfg(unix)]
#[test]
fn the_vsix_names_carry_universal_or_the_target() {
    for (args, name) in [
        (vec![], "oxabl-vscode-1.2.3-universal.vsix"),
        (
            vec!["--target", "linux-x64"],
            "oxabl-vscode-1.2.3-linux-x64.vsix",
        ),
    ] {
        let packaging = Packaging::new();
        let binary = packaging.binary("oxabl 1.2.3");
        let mut args = args;
        if !args.is_empty() {
            args.extend(["--binary", binary.to_str().unwrap()]);
        }

        let output = packaging.run_with(&args, &[("PNPM_PASS", "1")]);

        // The stand-in `pnpm` ends the run with 42 at `pnpm exec vsce package`.
        assert_eq!(output.status.code(), Some(42), "{}", text(&output.stderr));
        let log = packaging.pnpm_log();
        let package = log
            .lines()
            .find(|line| line.starts_with("pnpm exec vsce package"))
            .unwrap_or_else(|| panic!("no vsce package call:\n{log}"));
        let out = package
            .split_whitespace()
            .skip_while(|word| *word != "--out")
            .nth(1)
            .unwrap_or_else(|| panic!("no --out: {package}"));
        assert_eq!(Path::new(out).file_name().unwrap(), name, "{package}");
        assert!(!packaging.staged_dir_left());
    }
}
