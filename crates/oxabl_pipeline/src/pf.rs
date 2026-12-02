//! Startup parameter files (`-pf`) and whether they name .NET assemblies.
//!
//! A command names a parameter file with `-pf`. The file holds more startup
//! parameters, including another `-pf` or `-assemblies`. A file that cannot be
//! read may name anything, so it fails closed: the workspace may name
//! assemblies. A file that is read is scanned within fixed depth, file-count and
//! size bounds, and the bounds also fail closed.

use std::collections::HashSet;
use std::path::{Path, PathBuf};

use oxabl_workspace::FileSystem;

/// The most parameter files that one chain may nest.
const MAX_PF_DEPTH: usize = 8;
/// The most parameter files that one scan may read.
const MAX_PF_FILES: usize = 32;
/// The most bytes of one parameter file that a scan reads.
const MAX_PF_BYTES: usize = 1024 * 1024;

const _: () = assert!(MAX_PF_DEPTH > 0);
const _: () = assert!(MAX_PF_FILES > 0);
const _: () = assert!(MAX_PF_BYTES > 0);

/// What the commands and their parameter files say about assemblies.
pub(crate) struct PfScan {
    /// Whether the workspace may name .NET assemblies.
    pub(crate) has_assemblies: bool,
    /// Every parameter file the commands name, read or not, once.
    pub(crate) files: Vec<PathBuf>,
}

struct ScanState {
    result: PfScan,
    /// Files already read or found unreadable, so a cycle ends.
    visited: HashSet<PathBuf>,
    /// Files already in `result.files`.
    known_files: HashSet<PathBuf>,
}

/// Scan each command's arguments, in order, for `-assemblies` and `-pf`.
pub(crate) fn scan_commands(commands: &[&[String]], root: &Path, fs: &dyn FileSystem) -> PfScan {
    let mut state = ScanState {
        result: PfScan {
            has_assemblies: false,
            files: Vec::new(),
        },
        visited: HashSet::new(),
        known_files: HashSet::new(),
    };
    for command in commands {
        let words = command_words(command);
        scan_words(&words, root, fs, 0, &mut state);
    }
    state.result
}

/// The words of one command. An argument that holds no word still counts as
/// one empty argument, so a `-pf` before it has no path and fails closed.
fn command_words(command: &[String]) -> Vec<String> {
    let mut words = Vec::new();
    for argument in command {
        let before = words.len();
        words.extend(tokenize(argument, false));
        if words.len() == before {
            words.push(String::new());
        }
    }
    words
}

/// Split text into words. Whitespace separates words outside quotes, and the
/// quotes are removed. With `comments`, a `#` outside quotes removes the rest of
/// its line, as a parameter file reads it.
fn tokenize(text: &str, comments: bool) -> Vec<String> {
    let mut words = Vec::new();
    let mut word = String::new();
    let mut quote = None;
    let mut in_word = false;
    let mut chars = text.chars();
    while let Some(ch) = chars.next() {
        if comments && quote.is_none() && ch == '#' {
            if in_word {
                words.push(std::mem::take(&mut word));
                in_word = false;
            }
            for rest in chars.by_ref() {
                if rest == '\n' {
                    break;
                }
            }
            continue;
        }
        if let Some(delimiter) = quote {
            if ch == delimiter {
                quote = None;
            } else {
                word.push(ch);
            }
            in_word = true;
            continue;
        }
        match ch {
            '\'' | '"' => {
                quote = Some(ch);
                in_word = true;
            }
            _ if ch.is_whitespace() => {
                if in_word {
                    words.push(std::mem::take(&mut word));
                    in_word = false;
                }
            }
            _ => {
                word.push(ch);
                in_word = true;
            }
        }
    }
    if in_word {
        words.push(word);
    }
    words
}

fn is_assemblies_word(word: &str) -> bool {
    const FLAG: &str = "-assemblies";
    word.eq_ignore_ascii_case(FLAG)
        || (word
            .get(..FLAG.len())
            .is_some_and(|head| head.eq_ignore_ascii_case(FLAG))
            && matches!(word.as_bytes().get(FLAG.len()), Some(b'=' | b':')))
}

fn scan_words(
    words: &[String],
    root: &Path,
    fs: &dyn FileSystem,
    depth: usize,
    state: &mut ScanState,
) {
    assert!(depth <= MAX_PF_DEPTH, "the scan stops at the depth bound");
    let mut index = 0;
    while index < words.len() {
        let word = &words[index];
        if is_assemblies_word(word) {
            state.result.has_assemblies = true;
        } else if word.eq_ignore_ascii_case("-pf") {
            match words.get(index + 1) {
                Some(path) if !path.is_empty() => {
                    scan_parameter_file(path, root, fs, depth, state);
                    index += 1;
                }
                _ => state.result.has_assemblies = true,
            }
        }
        index += 1;
    }
}

fn scan_parameter_file(
    path: &str,
    root: &Path,
    fs: &dyn FileSystem,
    depth: usize,
    state: &mut ScanState,
) {
    assert!(depth <= MAX_PF_DEPTH, "the scan stops at the depth bound");
    let path = Path::new(path);
    let resolved = if path.is_absolute() {
        path.to_path_buf()
    } else {
        root.join(path)
    };
    if state.known_files.insert(resolved.clone()) {
        state.result.files.push(resolved.clone());
    }
    if state.visited.contains(&resolved) {
        return;
    }
    if depth >= MAX_PF_DEPTH || state.visited.len() >= MAX_PF_FILES {
        // The part that was not read may name assemblies.
        state.result.has_assemblies = true;
        return;
    }
    state.visited.insert(resolved.clone());
    let text = match fs.read(&resolved) {
        Ok(text) => text,
        Err(_) => {
            // Unreadable: it may name anything.
            state.result.has_assemblies = true;
            return;
        }
    };
    if text.len() > MAX_PF_BYTES {
        state.result.has_assemblies = true;
        return;
    }
    let words = tokenize(&text, true);
    scan_words(&words, root, fs, depth + 1, state);
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_workspace::InMemoryFileSystem;

    fn scan(fs: &InMemoryFileSystem, command: &[&str]) -> PfScan {
        let command: Vec<String> = command.iter().map(|word| (*word).to_string()).collect();
        scan_commands(&[&command], Path::new("/ws"), fs)
    }

    #[test]
    fn words_keep_quoted_text_and_drop_comments() {
        assert_eq!(
            tokenize("-db mydb # -assemblies asm\n-S 50000", true),
            ["-db", "mydb", "-S", "50000"]
        );
        assert_eq!(
            tokenize("-pf \"my dir/a.pf\"", false),
            ["-pf", "my dir/a.pf"]
        );
        assert_eq!(tokenize("-pf ''", false), ["-pf", ""]);
        assert_eq!(tokenize("# -pf a.pf\n-db x", true), ["-db", "x"]);
        assert_eq!(tokenize("-pf \"a#b.pf\"", true), ["-pf", "a#b.pf"]);
    }

    #[test]
    fn a_clean_parameter_file_does_not_name_assemblies() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(
            PathBuf::from("/ws/connect.pf"),
            "-db mydb -H host -S 50000\n# -assemblies asm\n",
        );
        let scan = scan(&fs, &["prowin", "-pf", "connect.pf"]);
        assert!(!scan.has_assemblies);
        assert_eq!(scan.files, [PathBuf::from("/ws/connect.pf")]);
    }

    #[test]
    fn a_parameter_file_names_assemblies_in_each_form() {
        for content in [
            "-assemblies asm\n",
            "-assemblies=asm\n",
            "-assemblies:asm\n",
            "-ASSEMBLIES asm\n",
        ] {
            let mut fs = InMemoryFileSystem::new();
            fs.insert(PathBuf::from("/ws/connect.pf"), content);
            let scan = scan(&fs, &["prowin", "-pf", "connect.pf"]);
            assert!(scan.has_assemblies, "{content}");
        }
        for command in [
            &["prowin", "-assemblies", "asm"][..],
            &["prowin", "-assemblies=asm"][..],
            &["prowin", "-assemblies:asm"][..],
        ] {
            assert!(scan(&InMemoryFileSystem::new(), command).has_assemblies);
        }
    }

    #[test]
    fn a_nested_parameter_file_is_read() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/ws/a.pf"), "-pf b.pf\n");
        fs.insert(PathBuf::from("/ws/b.pf"), "-db mydb\n");
        let clean = scan(&fs, &["prowin", "-pf", "a.pf"]);
        assert!(!clean.has_assemblies);
        assert_eq!(
            clean.files,
            [PathBuf::from("/ws/a.pf"), PathBuf::from("/ws/b.pf")]
        );
        fs.insert(PathBuf::from("/ws/b.pf"), "-assemblies asm\n");
        assert!(scan(&fs, &["prowin", "-pf", "a.pf"]).has_assemblies);
    }

    #[test]
    fn a_parameter_file_cycle_ends() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/ws/a.pf"), "-pf b.pf\n");
        fs.insert(PathBuf::from("/ws/b.pf"), "-pf a.pf\n");
        let scan = scan(&fs, &["prowin", "-pf", "a.pf"]);
        assert!(!scan.has_assemblies);
        assert_eq!(
            scan.files,
            [PathBuf::from("/ws/a.pf"), PathBuf::from("/ws/b.pf")]
        );
    }

    #[test]
    fn a_parameter_file_chain_past_the_depth_bound_fails_closed() {
        let mut fs = InMemoryFileSystem::new();
        // p0 through p7: MAX_PF_DEPTH files, the last one clean.
        for depth in 0..MAX_PF_DEPTH - 1 {
            fs.insert(
                PathBuf::from(format!("/ws/p{depth}.pf")),
                format!("-pf p{}.pf\n", depth + 1),
            );
        }
        fs.insert(
            PathBuf::from(format!("/ws/p{}.pf", MAX_PF_DEPTH - 1)),
            "-db mydb\n",
        );
        assert!(
            !scan(&fs, &["prowin", "-pf", "p0.pf"]).has_assemblies,
            "a chain of {MAX_PF_DEPTH} files is read"
        );
        // One more file makes the chain longer than the bound.
        fs.insert(
            PathBuf::from(format!("/ws/p{}.pf", MAX_PF_DEPTH - 1)),
            format!("-pf p{MAX_PF_DEPTH}.pf\n"),
        );
        fs.insert(
            PathBuf::from(format!("/ws/p{MAX_PF_DEPTH}.pf")),
            "-db mydb\n",
        );
        assert!(scan(&fs, &["prowin", "-pf", "p0.pf"]).has_assemblies);
    }

    #[test]
    fn a_missing_parameter_file_fails_closed_and_is_still_named() {
        let fs = InMemoryFileSystem::new();
        let scan = scan(&fs, &["prowin", "-pf", "missing.pf"]);
        assert!(scan.has_assemblies);
        assert_eq!(scan.files, [PathBuf::from("/ws/missing.pf")]);
    }

    #[test]
    fn a_dangling_or_empty_parameter_file_path_fails_closed() {
        let fs = InMemoryFileSystem::new();
        assert!(scan(&fs, &["prowin", "-pf"]).has_assemblies);
        assert!(scan(&fs, &["prowin", "-pf", ""]).has_assemblies);
        assert!(scan(&fs, &["prowin", "-pf \"\""]).has_assemblies);
        assert!(scan(&fs, &["prowin", "-pf", "   "]).has_assemblies);
    }

    #[test]
    fn a_quoted_parameter_file_path_may_hold_spaces() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/ws/my dir/a.pf"), "-db mydb\n");
        for command in [
            &["prowin", "-pf", "\"my dir/a.pf\""][..],
            &["prowin", "-pf \"my dir/a.pf\""][..],
            &["prowin", "-pf 'my dir/a.pf'"][..],
        ] {
            let scan = scan(&fs, command);
            assert!(!scan.has_assemblies, "{command:?}");
            assert_eq!(scan.files, [PathBuf::from("/ws/my dir/a.pf")]);
        }
    }

    #[test]
    fn more_parameter_files_than_the_file_bound_fail_closed() {
        let mut fs = InMemoryFileSystem::new();
        for index in 0..MAX_PF_FILES {
            fs.insert(PathBuf::from(format!("/ws/f{index}.pf")), "-db mydb\n");
        }
        let mut within = String::new();
        for index in 0..MAX_PF_FILES - 1 {
            within.push_str(&format!("-pf f{index}.pf\n"));
        }
        fs.insert(PathBuf::from("/ws/root.pf"), within.clone());
        assert!(!scan(&fs, &["prowin", "-pf", "root.pf"]).has_assemblies);

        let mut beyond = within;
        beyond.push_str(&format!("-pf f{}.pf\n", MAX_PF_FILES - 1));
        fs.insert(PathBuf::from("/ws/root.pf"), beyond);
        assert!(scan(&fs, &["prowin", "-pf", "root.pf"]).has_assemblies);
    }

    #[test]
    fn a_parameter_file_past_the_size_bound_fails_closed() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(
            PathBuf::from("/ws/huge.pf"),
            "-db mydb\n".repeat(MAX_PF_BYTES),
        );
        assert!(scan(&fs, &["prowin", "-pf", "huge.pf"]).has_assemblies);
    }
}
