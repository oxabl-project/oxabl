//! Name-to-path search over the configured include paths.
//!
//! Reuses the workspace's existing policy for *what* a candidate may be — the
//! root extension set of [`is_root_file`], where `.i` is never a root — and the
//! configured path list, but **not**
//! [`FileSystem::resolve_include`]:
//! its first-match-wins contract is the wrong answer here.
//!
//! # Why exactly-one-match, not first-match-wins
//!
//! An include splice is textual and the AVM's PROPATH genuinely shadows: the
//! first `{shared.i}` on the path is *the* file, and picking it is correct. A
//! `RUN` link is a different question — it decides which file's declarations a
//! call site is attributed to, across the whole program graph. Two path entries
//! carrying the same program name means the workspace cannot tell us which one
//! is meant, and a wrong link is poison where a missing one is merely quiet:
//! downstream, a conservative edge is useful and a wrong edge corrupts every
//! answer derived from it. So this search checks **every** entry and declines
//! ([`IndexAnswer::Unknowable`]) rather than guessing.
//!
//! # Case folding: two spellings, tried in order
//!
//! An [`IndexName`] is case-folded for *identity* but carries the spelling the
//! source used ([`IndexName::as_written`]), and a path must be derived from the
//! latter: on a case-sensitive filesystem `USING MyApp.Cache` lives in
//! `MyApp/Cache.cls`, and the folded `myapp/cache.cls` simply is not there.
//! Deriving from the folded name alone is why cross-file resolution used to
//! fail on Linux.
//!
//! So [`find_name`] tries the as-written path first and the folded path second.
//! The second attempt is not redundant: an all-lower-case checkout is common
//! (that is what a case-insensitive filesystem's users produce), and a source
//! file is free to spell the same class `MyApp.Cache`. When the two spellings
//! coincide — the source already wrote the name in lower case — the fallback is
//! skipped, so the extra attempt costs nothing in the ordinary case. There is
//! still no directory listing on the
//! [`FileSystem`] trait, so these two candidates
//! are the whole search space; a third casing nobody wrote is not guessed at.
//!
//! # How that composes with exactly-one-match
//!
//! Ambiguity means **two path entries matching the same candidate spelling** —
//! that is the case where the workspace genuinely cannot say which file is
//! meant. If the as-written spelling matches one entry and the folded spelling
//! would match a *different* one, that is not treated as ambiguous: the
//! as-written match wins. The reading is that those are one logical ABL name
//! that two checkouts happen to spell differently on disk, and the spelling the
//! source actually used is the better evidence of which was meant — declining
//! there would make a correct, unambiguous lookup fail because some other
//! directory holds a lower-cased copy. That is also why an `Unknowable` from
//! the first attempt short-circuits rather than falling through: it already
//! found the ambiguity worth declining over.

use std::path::{Component, Path, PathBuf};

use crate::declared::{Declared, declared_name};
use oxabl_semantic::{IndexAnswer, IndexName};
use oxabl_workspace::{FileSystem, is_root_file, normalize_run_extension};

/// Resolve `.` and `..` segments in `path` **textually**, leaving everything else
/// byte-identical.
///
/// Deliberately *not* [`std::fs::canonicalize`]. That touches the real
/// filesystem — it stats every component and follows symlinks — which this crate
/// cannot do: every lookup goes through the
/// [`FileSystem`] abstraction, whose two
/// implementations are a real-filesystem adapter and an in-memory map. The
/// in-memory one is what the tests and the browser client run on, and there is
/// nothing on disk for `canonicalize` to resolve against. A lexical normalization
/// is also the *right* answer for the two jobs below, both of which are about the
/// spelling of a key rather than about disk identity.
///
/// A leading `..` that has nothing to pop is **kept**, which is what makes
/// "this path escapes its base" observable to a caller — see [`find_unique`].
/// After a root, `..` is dropped, matching POSIX's treatment of `/..` as `/`.
pub fn normalize_lexically(path: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    // Tracks how many trailing components are poppable `Normal` ones. A `..`
    // cannot pop a `RootDir`, a `Prefix`, or another `..`.
    let mut poppable = 0usize;
    let mut rooted = false;
    for component in path.components() {
        match component {
            Component::Prefix(_) => out.push(component.as_os_str()),
            Component::RootDir => {
                rooted = true;
                out.push(component.as_os_str());
            }
            // `a/./b` and `a/b` name the same file, so `.` contributes nothing.
            Component::CurDir => {}
            Component::ParentDir => {
                if poppable > 0 {
                    out.pop();
                    poppable -= 1;
                } else if !rooted {
                    // Nothing to pop and no root to absorb it: the path really
                    // does reach outside its base, and the `..` has to survive so
                    // a caller can see that.
                    out.push("..");
                }
            }
            Component::Normal(part) => {
                out.push(part);
                poppable += 1;
            }
        }
    }
    out
}

/// The directory the root-relative paths of the file at `file`, with the text
/// `source`, are resolved against: the compiler's base directory of the file.
///
/// For a procedure it is the file's directory. For a class it is the package
/// root: the directory minus one component for each package segment of the
/// name its `CLASS`, `INTERFACE` or `ENUM` statement writes out, as the
/// compiler searches from there. A class whose name is not written out, or
/// whose directory does not end with its package path, keeps its own
/// directory. `None` when `file` has no directory.
pub fn search_base(file: &Path, source: &str) -> Option<PathBuf> {
    let dir = normalize_lexically(file.parent()?);
    if !is_class_file(file) {
        return Some(dir);
    }
    let declared = declared_in_head(source);
    let root = declared.name().and_then(|name| package_root(&dir, name));
    Some(root.unwrap_or(dir))
}

/// How much of a source `search_base` lexes first.
const HEAD_BYTES: usize = 4096;

/// [`declared_name`](crate::declared::declared_name) from the head of
/// `source`, which is almost always enough, cut at the end of a line so that no
/// name is cut in two. A head that shows no statement gives the answer for
/// the whole source.
fn declared_in_head(source: &str) -> Declared {
    if source.len() > HEAD_BYTES
        && let Some(cut) = source.as_bytes()[..HEAD_BYTES]
            .iter()
            .rposition(|byte| *byte == b'\n')
    {
        let declared = declared_name(&source[..cut]);
        if declared != Declared::Absent {
            return declared;
        }
    }
    declared_name(source)
}

fn is_class_file(file: &Path) -> bool {
    file.extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case(CLASS_EXTENSION))
}

/// `dir` without the package segments of the class `name`, compared ignoring
/// ASCII case, or `None` when `dir` does not end with them.
fn package_root(dir: &Path, name: &str) -> Option<PathBuf> {
    let packages: Vec<&str> = name.split('.').collect();
    let packages = &packages[..packages.len() - 1];
    let components: Vec<Component<'_>> = dir.components().collect();
    let keep = components.len().checked_sub(packages.len())?;
    let ends_with_package = components[keep..]
        .iter()
        .zip(packages)
        .all(|(component, package)| match component {
            Component::Normal(part) => part
                .to_str()
                .is_some_and(|part| part.eq_ignore_ascii_case(package)),
            _ => false,
        });
    ends_with_package.then(|| components[..keep].iter().collect())
}

/// The search paths of a file whose base directory is `base` (see
/// [`search_base`]): each of `root_relative` resolved against `base`, then
/// `include_paths`, each once, in order.
///
/// `include_paths` alone when `root_relative` is empty or there is no base.
pub fn root_include_paths(
    base: Option<&Path>,
    root_relative: &[PathBuf],
    include_paths: &[PathBuf],
) -> Vec<PathBuf> {
    let Some(dir) = base.filter(|_| !root_relative.is_empty()) else {
        return include_paths.to_vec();
    };
    let mut paths: Vec<PathBuf> = Vec::with_capacity(root_relative.len() + include_paths.len());
    for path in root_relative
        .iter()
        .map(|entry| normalize_lexically(&dir.join(entry)))
        .chain(include_paths.iter().cloned())
    {
        if !paths.contains(&path) {
            paths.push(path);
        }
    }
    paths
}

/// Extension of an ABL class file. A qualified class name maps onto a path by
/// replacing dots with separators and appending this — the standard ABL
/// convention, and the reason no separate class-path setting is needed.
const CLASS_EXTENSION: &str = "cls";

/// The relative path a qualified class name maps onto, in the casing the source
/// spelled the name in.
pub fn class_path(name: &IndexName) -> PathBuf {
    class_path_from(name.as_written())
}

/// The same path in the folded casing — the fallback candidate, for a checkout
/// whose files are all lower case.
pub fn folded_class_path(name: &IndexName) -> PathBuf {
    class_path_from(name.as_str())
}

fn class_path_from(qualified: &str) -> PathBuf {
    let mut relative = String::with_capacity(qualified.len() + CLASS_EXTENSION.len() + 1);
    for (i, part) in qualified.split('.').enumerate() {
        if i > 0 {
            relative.push(std::path::MAIN_SEPARATOR);
        }
        relative.push_str(part);
    }
    relative.push('.');
    relative.push_str(CLASS_EXTENSION);
    PathBuf::from(relative)
}

/// The relative path a literal `RUN` target maps onto, in the casing the source
/// spelled it in.
///
/// A `RUN` target is written as a path already (`post-order.p`,
/// `orders/calc-total.p`), so it is taken as written, bar the separator
/// spelling; [`find_unique`] is what rejects a spelling that is not a root file.
pub fn program_path(target: &IndexName) -> PathBuf {
    program_relative(target.as_written())
}

/// The same path in the folded casing — the fallback candidate.
pub fn folded_program_path(target: &IndexName) -> PathBuf {
    program_relative(target.as_str())
}

/// A `RUN` target as a path. The AVM reads `\` as a separator on every
/// platform, so `util\export.p` names the file `util/export.p`.
fn program_relative(target: &str) -> PathBuf {
    if target.contains('\\') {
        PathBuf::from(target.replace('\\', "/"))
    } else {
        PathBuf::from(target)
    }
}

/// Which of the two name-to-path conventions a lookup uses.
///
/// An enum rather than two near-identical search functions so the
/// two-spellings-in-order policy lives in exactly one place and cannot drift
/// between the class path and the `RUN` path.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameKind {
    /// Dots become separators and `.cls` is appended.
    Class,
    /// The name is already a path; taken verbatim.
    Program,
}

/// The source extensions tried, in order, for a `RUN` target written without one,
/// when the workspace does not configure its own (`[workspace.sources].run_extensions`).
///
/// The AVM tries compiled code first (`name.r`), then source. A dependency answer
/// is about source, so `.r` is not in the list; `.p` and `.w` are the program
/// extensions the AVM would otherwise reach.
pub const BARE_PROGRAM_EXTENSIONS: &[&str] = &["p", "w"];

/// Whether the last segment of a `RUN` target carries an extension.
///
/// The last segment only, so a directory named `util.d` is not mistaken for one.
/// Whether a `RUN` target names r-code (`RUN x.r`, ASCII case ignored). Its
/// source is not searched: the runtime runs the r-code, and a build may write
/// that file at any time, so it is never read as source and its absence is
/// never a fact of the workspace.
pub(crate) fn names_rcode(target: &str) -> bool {
    target
        .rsplit(['/', '\\'])
        .next()
        .and_then(|last| last.rsplit_once('.'))
        .is_some_and(|(stem, extension)| !stem.is_empty() && extension.eq_ignore_ascii_case("r"))
}

fn has_extension(target: &str) -> bool {
    target
        .rsplit(['/', '\\'])
        .next()
        .is_some_and(|last| last.contains('.'))
}

/// Locate the file `name` names: the as-written spelling first, the folded
/// spelling second when the two differ.
///
/// A program target without an extension tries each of
/// [`BARE_PROGRAM_EXTENSIONS`] in order, stopping at the first that is not
/// [`IndexAnswer::NotFound`]. Each extension keeps the exactly-one-match rule on
/// its own, so a name matching `name.p` in two path entries is ambiguous even
/// though `name.w` might exist.
///
/// This is the entry point an index should call. See the module docs for why
/// two spellings are tried, and for what happens when they match different path
/// entries (the as-written match wins; that is not an ambiguity).
pub fn find_name(
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    name: &IndexName,
    kind: NameKind,
) -> IndexAnswer<PathBuf> {
    find_name_with(fs, include_paths, name, kind, BARE_PROGRAM_EXTENSIONS)
}

/// [`find_name`] with the extensions an extensionless program target is tried
/// with spelled out, in order. They are ignored for a class name and for a
/// program target that already has an extension.
///
/// Entries are normalized here ([`normalize_run_extension`]: a leading dot and
/// surrounding whitespace go, unusable entries and repeats are skipped), so a
/// caller that builds the list by hand gets the same lookup as one that went
/// through the configuration.
///
/// For each extension the candidates are tried in one fixed order, with the
/// first that is not [`IndexAnswer::NotFound`] winning: name as written with the
/// extension as written, folded name with the lower-case extension, name as
/// written with the lower-case extension, folded name with the extension as
/// written. For a lower-case extension the last two repeat the first two and
/// are skipped.
pub fn find_name_with<E: AsRef<str>>(
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    name: &IndexName,
    kind: NameKind,
    bare_extensions: &[E],
) -> IndexAnswer<PathBuf> {
    if kind == NameKind::Program && names_rcode(name.as_written()) {
        return IndexAnswer::Unknowable;
    }
    if kind == NameKind::Program && !has_extension(name.as_written()) {
        let mut tried: Vec<&str> = Vec::with_capacity(bare_extensions.len());
        for extension in bare_extensions {
            let Some(extension) = normalize_run_extension(extension.as_ref()) else {
                continue;
            };
            if tried.contains(&extension) {
                continue;
            }
            tried.push(extension);
            let lower = extension.to_ascii_lowercase();
            let mut answer = find_spellings(
                fs,
                include_paths,
                &with_extension(name.as_written(), extension),
                &with_extension(name.as_str(), &lower),
                ExtensionPolicy::AnyButInclude,
            );
            if answer == IndexAnswer::NotFound && lower != extension {
                answer = find_spellings(
                    fs,
                    include_paths,
                    &with_extension(name.as_written(), &lower),
                    &with_extension(name.as_str(), extension),
                    ExtensionPolicy::AnyButInclude,
                );
            }
            if answer != IndexAnswer::NotFound {
                return answer;
            }
        }
        return IndexAnswer::NotFound;
    }

    let (written, folded, policy) = match kind {
        // A derived class path always ends in `.cls`, so either policy admits it;
        // naming the stricter one keeps the derivation honest.
        NameKind::Class => (
            class_path(name),
            folded_class_path(name),
            ExtensionPolicy::WalkRoots,
        ),
        NameKind::Program => (
            program_path(name),
            folded_program_path(name),
            ExtensionPolicy::AnyButInclude,
        ),
    };
    find_spellings(fs, include_paths, &written, &folded, policy)
}

/// Every file [`find_name_with`] would choose among for `name`, each once.
///
/// For a caller that shows the user the candidates of an ambiguous name, such
/// as go to definition, rather than declining. The same candidate paths in the
/// same order, the same extension policy and the same refusal to leave the
/// include paths; for an extensionless program target, the files of the first
/// extension that matches anything. Empty for r-code and for no match.
pub fn find_candidates_with<E: AsRef<str>>(
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    name: &IndexName,
    kind: NameKind,
    bare_extensions: &[E],
) -> Vec<PathBuf> {
    if kind == NameKind::Program && names_rcode(name.as_written()) {
        return Vec::new();
    }
    let mut groups: Vec<(Vec<PathBuf>, ExtensionPolicy)> = Vec::new();
    match kind {
        NameKind::Class => groups.push((
            vec![class_path(name), folded_class_path(name)],
            ExtensionPolicy::WalkRoots,
        )),
        NameKind::Program if has_extension(name.as_written()) => groups.push((
            vec![program_path(name), folded_program_path(name)],
            ExtensionPolicy::AnyButInclude,
        )),
        NameKind::Program => {
            let mut tried: Vec<&str> = Vec::new();
            for extension in bare_extensions {
                let Some(extension) = normalize_run_extension(extension.as_ref()) else {
                    continue;
                };
                if tried.contains(&extension) {
                    continue;
                }
                tried.push(extension);
                let lower = extension.to_ascii_lowercase();
                groups.push((
                    vec![
                        with_extension(name.as_written(), extension),
                        with_extension(name.as_str(), &lower),
                        with_extension(name.as_written(), &lower),
                        with_extension(name.as_str(), extension),
                    ],
                    ExtensionPolicy::AnyButInclude,
                ));
            }
        }
    }
    for (relatives, policy) in groups {
        let mut found: Vec<PathBuf> = Vec::new();
        for relative in &relatives {
            if !policy.admits(relative)
                || relative.is_absolute()
                || relative.has_root()
                || normalize_lexically(relative).starts_with("..")
            {
                continue;
            }
            for dir in include_paths {
                if let Some(candidate) = fs.resolve_existing_in(dir, relative) {
                    let candidate = normalize_lexically(&candidate);
                    if !found.contains(&candidate) {
                        found.push(candidate);
                    }
                }
            }
        }
        if !found.is_empty() {
            return found;
        }
    }
    Vec::new()
}

/// [`find_name_with`]'s fallback for a workspace that opted into case-insensitive
/// lookup: match the relative path against the real directory contents ignoring
/// ASCII case, via [`FileSystem::find_ignoring_case`].
///
/// Call it after the exact search answered [`IndexAnswer::NotFound`]. The same
/// rules hold: the extension policy, no escaping the include paths, and exactly
/// one distinct file across every entry and candidate extension, else
/// [`IndexAnswer::Unknowable`].
pub fn find_name_ignoring_case<E: AsRef<str>>(
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    name: &IndexName,
    kind: NameKind,
    bare_extensions: &[E],
) -> IndexAnswer<PathBuf> {
    if kind == NameKind::Program && names_rcode(name.as_written()) {
        return IndexAnswer::Unknowable;
    }
    let mut candidates: Vec<(PathBuf, ExtensionPolicy)> = Vec::new();
    match kind {
        NameKind::Class => candidates.push((class_path(name), ExtensionPolicy::WalkRoots)),
        NameKind::Program if has_extension(name.as_written()) => {
            candidates.push((program_path(name), ExtensionPolicy::AnyButInclude));
        }
        NameKind::Program => {
            for extension in bare_extensions {
                if let Some(extension) = normalize_run_extension(extension.as_ref()) {
                    candidates.push((
                        with_extension(name.as_written(), extension),
                        ExtensionPolicy::AnyButInclude,
                    ));
                }
            }
        }
    }
    // The first extension that finds anything decides, as in the exact search.
    for (relative, policy) in candidates {
        if !policy.admits(&relative)
            || relative.is_absolute()
            || relative.has_root()
            || normalize_lexically(&relative).starts_with("..")
        {
            continue;
        }
        let mut found: Vec<PathBuf> = Vec::new();
        for dir in include_paths {
            for path in fs.find_ignoring_case(dir, &relative) {
                if !found.contains(&path) {
                    found.push(path);
                }
            }
        }
        match found.len() {
            0 => {}
            1 => return IndexAnswer::Found(found.remove(0)),
            _ => return IndexAnswer::Unknowable,
        }
    }
    IndexAnswer::NotFound
}

fn with_extension(target: &str, extension: &str) -> PathBuf {
    program_relative(&format!("{target}.{extension}"))
}

/// The two-spellings search: `written` first, `folded` when it differs.
fn find_spellings(
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    written: &Path,
    folded: &Path,
    policy: ExtensionPolicy,
) -> IndexAnswer<PathBuf> {
    match find_unique_with_policy(fs, include_paths, written, policy) {
        IndexAnswer::Found(path) => return IndexAnswer::Found(path),
        // Already ambiguous under the spelling the source used; a second
        // candidate cannot un-ambiguate it.
        IndexAnswer::Unknowable => return IndexAnswer::Unknowable,
        // `find_unique` locates files; it never reads one, so it has no way to
        // reach a verdict about usability. The arm exists for exhaustiveness and
        // is passed straight through rather than folded into the retry, since a
        // second spelling would not make a located file readable either.
        IndexAnswer::Unusable => return IndexAnswer::Unusable,
        IndexAnswer::NotFound => {}
    }

    if folded == written {
        // The source already wrote the name folded, so the fallback would
        // re-run the identical search.
        return IndexAnswer::NotFound;
    }
    find_unique_with_policy(fs, include_paths, folded, policy)
}

/// Search every entry of `include_paths` for `relative`, insisting on exactly
/// one match.
///
/// - no match, a `relative` that is not a root file, or one that would search
///   outside the include paths → [`IndexAnswer::NotFound`]
/// - exactly one match → [`IndexAnswer::Found`]
/// - two entries carrying distinct matching files → [`IndexAnswer::Unknowable`]
///
/// Two entries that resolve to the *same* path (a duplicated PROPATH entry) are
/// one match, not an ambiguity: there is only one file, so nothing is undecided.
///
/// There is no implicit current directory, so a caller that wants `.` searched
/// puts it on the path list.
///
/// # A name may not escape the include paths
///
/// `relative` comes from source text — the operand of a literal `RUN`, or a class
/// name — so it can be anything a file wrote, including `/etc/passwd.p` or
/// `../../secrets/keys.p`. `dir.join(relative)` follows the platform rule that an
/// *absolute* right-hand side replaces the directory entirely, and a `..` prefix
/// walks out of it, so either shape would search somewhere the workspace never
/// configured. Both answer `NotFound` instead.
///
/// That is a contract statement, not a hardening afterthought: the search's rule
/// is "the configured paths, no implicit current directory, no
/// relative-to-current-file resolution," and a name that reaches outside the path
/// list has no answer *within* the contract. Declining is the same conservative
/// choice the exactly-one-match rule makes — a missing link is quiet, a wrong one
/// corrupts everything derived from it.
pub fn find_unique(
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    relative: &Path,
) -> IndexAnswer<PathBuf> {
    find_unique_with_policy(fs, include_paths, relative, ExtensionPolicy::WalkRoots)
}

/// Which extensions a candidate path may carry.
///
/// The walk and a name lookup want different answers, and conflating them cost a
/// real codebase a wave of false `undefined-symbol` findings.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExtensionPolicy {
    /// [`is_root_file`]'s set — `.p`, `.w`, `.cls`, `.v`. What a *walk* should
    /// collect: a directory tree offers no evidence about which files are
    /// programs, so the walk picks the conventional extensions and nothing else.
    WalkRoots,
    /// Anything except `.i`. What a **literal `RUN` target** should accept,
    /// because the author wrote the path: `RUN util/row-count.pp` names that
    /// file and no other, and oxabl declining to look because `.pp` is not one of
    /// the four conventional extensions makes it report a file that plainly
    /// exists as absent from the workspace. `.i` stays excluded — the one
    /// extension the workspace policy is actually *about*, since an include
    /// fragment is never a unit of its own.
    AnyButInclude,
}

impl ExtensionPolicy {
    fn admits(self, path: &Path) -> bool {
        match self {
            ExtensionPolicy::WalkRoots => is_root_file(path),
            ExtensionPolicy::AnyButInclude => path
                .extension()
                .and_then(|ext| ext.to_str())
                .is_some_and(|ext| !ext.eq_ignore_ascii_case("i")),
        }
    }
}

/// [`find_unique`] under an explicit [`ExtensionPolicy`].
pub fn find_unique_with_policy(
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    relative: &Path,
    policy: ExtensionPolicy,
) -> IndexAnswer<PathBuf> {
    // The extension policy, applied before any I/O: `.i` is never a root, so no
    // amount of searching should turn an include fragment into a class or a
    // program.
    if !policy.admits(relative) {
        return IndexAnswer::NotFound;
    }
    // Checked before the join, because after it the escape is indistinguishable
    // from a legitimately configured path. `has_root` as well as `is_absolute`:
    // on Windows a rooted-but-not-absolute `\foo.p` also replaces the directory's
    // path component.
    if relative.is_absolute() || relative.has_root() {
        return IndexAnswer::NotFound;
    }
    if normalize_lexically(relative).starts_with("..") {
        return IndexAnswer::NotFound;
    }

    let mut found: Option<PathBuf> = None;
    for dir in include_paths {
        let Some(candidate) = fs.resolve_existing_in(dir, relative) else {
            continue;
        };
        match &found {
            None => found = Some(candidate),
            Some(first) if *first == candidate => {}
            Some(_) => return IndexAnswer::Unknowable,
        }
    }
    found.map_or(IndexAnswer::NotFound, IndexAnswer::Found)
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_workspace::InMemoryFileSystem;

    fn fs_with(paths: &[&str]) -> InMemoryFileSystem {
        let mut fs = InMemoryFileSystem::new();
        for path in paths {
            fs.insert(PathBuf::from(path), "/* fixture */");
        }
        fs
    }

    fn dirs(entries: &[&str]) -> Vec<PathBuf> {
        entries.iter().map(PathBuf::from).collect()
    }

    #[test]
    fn a_qualified_class_name_maps_onto_a_cls_path() {
        // The primary candidate keeps the source casing — that is what makes the
        // lookup work on a case-sensitive filesystem — and the fallback folds it.
        assert_eq!(
            class_path(&IndexName::new("Orders.Total-Calc")),
            PathBuf::from("Orders").join("Total-Calc.cls")
        );
        assert_eq!(
            folded_class_path(&IndexName::new("Orders.Total-Calc")),
            PathBuf::from("orders").join("total-calc.cls")
        );
        assert_eq!(
            class_path(&IndexName::new("standalone")),
            PathBuf::from("standalone.cls")
        );
    }

    #[test]
    fn a_name_already_written_folded_yields_one_candidate() {
        // Both derivations coincide, which is the case `find_name` detects to
        // skip the redundant second search.
        let name = IndexName::new("orders.total-calc");
        assert_eq!(class_path(&name), folded_class_path(&name));
        assert_eq!(program_path(&name), folded_program_path(&name));
    }

    #[test]
    fn the_as_written_spelling_is_searched_before_the_folded_one() {
        let fs = fs_with(&["/src/MyApp/Cache.cls"]);
        assert_eq!(
            find_name(
                &fs,
                &dirs(&["/src"]),
                &IndexName::new("MyApp.Cache"),
                NameKind::Class
            ),
            IndexAnswer::Found(PathBuf::from("/src/MyApp/Cache.cls"))
        );
    }

    #[test]
    fn a_configured_extension_is_tried_as_written_and_then_in_lower_case() {
        let paths = dirs(&["/src"]);
        let name = IndexName::new("Sub");
        let upper = ["P".to_string()];
        assert_eq!(
            find_name_with(
                &fs_with(&["/src/sub.p"]),
                &paths,
                &name,
                NameKind::Program,
                &upper
            ),
            IndexAnswer::Found(PathBuf::from("/src/sub.p"))
        );
        assert_eq!(
            find_name_with(
                &fs_with(&["/src/Sub.P"]),
                &paths,
                &name,
                NameKind::Program,
                &upper
            ),
            IndexAnswer::Found(PathBuf::from("/src/Sub.P"))
        );
    }

    #[test]
    fn an_upper_case_extension_still_finds_the_name_as_written() {
        // Written name with the lower-case extension: the same file the default
        // list finds.
        let name = IndexName::new("Mixed");
        for extensions in [["P"], ["p"]] {
            assert_eq!(
                find_name_with(
                    &fs_with(&["/src/Mixed.p"]),
                    &dirs(&["/src"]),
                    &name,
                    NameKind::Program,
                    &extensions
                ),
                IndexAnswer::Found(PathBuf::from("/src/Mixed.p")),
                "extensions {extensions:?}"
            );
        }
        // Folded name with the extension as written.
        assert_eq!(
            find_name_with(
                &fs_with(&["/src/mixed.P"]),
                &dirs(&["/src"]),
                &name,
                NameKind::Program,
                &["P"]
            ),
            IndexAnswer::Found(PathBuf::from("/src/mixed.P"))
        );
    }

    #[test]
    fn a_hand_built_extension_list_is_normalized_like_a_configured_one() {
        let paths = dirs(&["/src"]);
        let fs = fs_with(&["/src/sub.p", "/src/sub.w"]);
        let name = IndexName::new("sub");
        let found =
            |extensions: &[&str]| find_name_with(&fs, &paths, &name, NameKind::Program, extensions);
        assert_eq!(
            found(&[".p"]),
            IndexAnswer::Found(PathBuf::from("/src/sub.p"))
        );
        assert_eq!(
            found(&[" .w ", "p"]),
            IndexAnswer::Found(PathBuf::from("/src/sub.w"))
        );
        assert_eq!(
            found(&["", "a/b", "."]),
            IndexAnswer::NotFound,
            "unusable entries link nothing"
        );
        assert_eq!(
            found(&["", ".p"]),
            IndexAnswer::Found(PathBuf::from("/src/sub.p"))
        );
    }

    #[test]
    fn a_folded_checkout_resolves_a_mixed_case_source_spelling() {
        // The fallback: the files are all lower case (what a case-insensitive
        // filesystem's users produce) while the source writes mixed case.
        let fs = fs_with(&["/src/myapp/cache.cls", "/src/calc-total.p"]);
        let paths = dirs(&["/src"]);
        assert_eq!(
            find_name(&fs, &paths, &IndexName::new("MyApp.Cache"), NameKind::Class),
            IndexAnswer::Found(PathBuf::from("/src/myapp/cache.cls"))
        );
        assert_eq!(
            find_name(
                &fs,
                &paths,
                &IndexName::new("Calc-Total.p"),
                NameKind::Program
            ),
            IndexAnswer::Found(PathBuf::from("/src/calc-total.p"))
        );
    }

    #[test]
    fn neither_spelling_present_is_not_found() {
        let fs = fs_with(&["/src/myapp/other.cls"]);
        assert_eq!(
            find_name(
                &fs,
                &dirs(&["/src"]),
                &IndexName::new("MyApp.Cache"),
                NameKind::Class
            ),
            IndexAnswer::NotFound
        );
    }

    #[test]
    fn ambiguity_under_the_as_written_spelling_still_declines() {
        // Two entries matching the *same* candidate: the case the one-match rule
        // exists for, and the fallback must not paper over it.
        let fs = fs_with(&["/first/Calc-Total.p", "/second/Calc-Total.p"]);
        assert_eq!(
            find_name(
                &fs,
                &dirs(&["/first", "/second"]),
                &IndexName::new("Calc-Total.p"),
                NameKind::Program
            ),
            IndexAnswer::Unknowable
        );
    }

    #[test]
    fn a_split_across_spellings_resolves_to_the_as_written_match() {
        // The as-written spelling is on one entry and the folded spelling on
        // another. Documented decision: one logical name spelled two ways on
        // disk, so the spelling the source used wins and this is not ambiguous.
        // Ambiguity means two entries matching the same candidate.
        let fs = fs_with(&["/first/MyApp/Cache.cls", "/second/myapp/cache.cls"]);
        assert_eq!(
            find_name(
                &fs,
                &dirs(&["/first", "/second"]),
                &IndexName::new("MyApp.Cache"),
                NameKind::Class
            ),
            IndexAnswer::Found(PathBuf::from("/first/MyApp/Cache.cls"))
        );
    }

    #[test]
    fn a_class_with_no_file_on_the_paths_is_not_found() {
        let fs = fs_with(&["/src/orders/total-calc.cls"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/src"]),
                &class_path(&IndexName::new("orders.missing"))
            ),
            IndexAnswer::NotFound
        );
    }

    #[test]
    fn the_second_of_three_entries_is_searched() {
        // Order is *searched*, not assumed: a hit on entry two proves the loop
        // does not stop at the first entry.
        let fs = fs_with(&["/second/orders/total-calc.cls"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/first", "/second", "/third"]),
                &class_path(&IndexName::new("orders.total-calc"))
            ),
            IndexAnswer::Found(PathBuf::from("/second/orders/total-calc.cls"))
        );
    }

    #[test]
    fn a_program_on_one_path_entry_resolves() {
        let fs = fs_with(&["/src/orders/calc-total.p"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/other", "/src"]),
                &program_path(&IndexName::new("orders/calc-total.p"))
            ),
            IndexAnswer::Found(PathBuf::from("/src/orders/calc-total.p"))
        );
    }

    #[test]
    fn a_program_on_two_entries_is_unknowable_not_the_first_match() {
        let fs = fs_with(&["/first/calc-total.p", "/second/calc-total.p"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/first", "/second"]),
                &program_path(&IndexName::new("calc-total.p"))
            ),
            IndexAnswer::Unknowable
        );
    }

    #[test]
    fn a_duplicated_path_entry_is_one_match_not_an_ambiguity() {
        let fs = fs_with(&["/src/calc-total.p"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/src", "/src"]),
                &program_path(&IndexName::new("calc-total.p"))
            ),
            IndexAnswer::Found(PathBuf::from("/src/calc-total.p"))
        );
    }

    #[test]
    fn a_program_with_no_match_is_not_found() {
        let fs = fs_with(&["/src/calc-total.p"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/src"]),
                &program_path(&IndexName::new("post-order.p"))
            ),
            IndexAnswer::NotFound
        );
    }

    #[test]
    fn an_absolute_run_target_is_not_searched_outside_the_include_paths() {
        // `dir.join("/etc/thing.p")` is `/etc/thing.p` — the configured directory
        // vanishes. The file is right there and present, and the answer is still
        // `NotFound`, because it is not on the paths the workspace configured.
        let fs = fs_with(&["/etc/thing.p", "/src/thing.p"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/src"]),
                &program_path(&IndexName::new("/etc/thing.p"))
            ),
            IndexAnswer::NotFound
        );
        // The control: the same name *relative* resolves, so the rejection is about
        // the absolute spelling rather than about the fixture.
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/src"]),
                &program_path(&IndexName::new("thing.p"))
            ),
            IndexAnswer::Found(PathBuf::from("/src/thing.p"))
        );
    }

    #[test]
    fn a_run_target_that_climbs_out_with_dot_dot_is_not_searched() {
        // `/src/sub` joined with `../../outside/thing.p` reaches `/outside`, which
        // is not on the path list. A `..` that stays *inside* the entry is fine —
        // it names a file the entry really does cover — so only the escaping shape
        // is rejected.
        let fs = fs_with(&["/outside/thing.p", "/src/other/thing.p"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/src/sub"]),
                &program_path(&IndexName::new("../../outside/thing.p"))
            ),
            IndexAnswer::NotFound
        );
        // And the escape check itself does not object to a `..` that cancels out
        // within the entry — that names a file the entry really does cover, so the
        // gate has to distinguish the two rather than reject every `..`. Asserted
        // on the predicate rather than through `find_unique`, because
        // `InMemoryFileSystem` matches path keys literally: the joined
        // `/src/sub/../other/thing.p` is not a key it holds, so a round trip would
        // answer `NotFound` for a reason that has nothing to do with the gate.
        assert!(
            !normalize_lexically(Path::new("sub/../other/thing.p")).starts_with(".."),
            "a `..` that cancels out within the entry is not an escape"
        );
    }

    #[test]
    fn normalize_lexically_resolves_dot_and_dot_dot_without_touching_disk() {
        // No file in this test exists anywhere; the point is that the answer does
        // not depend on one, which is why `canonicalize` is not what this does.
        assert_eq!(
            normalize_lexically(Path::new("a/./b/../c.p")),
            PathBuf::from("a/c.p")
        );
        assert_eq!(
            normalize_lexically(Path::new("/src/./sub/../thing.p")),
            PathBuf::from("/src/thing.p")
        );
        // An escaping `..` survives, which is what makes the escape detectable.
        assert_eq!(
            normalize_lexically(Path::new("../../thing.p")),
            PathBuf::from("../../thing.p")
        );
        assert_eq!(
            normalize_lexically(Path::new("a/../../thing.p")),
            PathBuf::from("../thing.p")
        );
        // A rooted `..` is absorbed, matching POSIX's `/..` == `/`.
        assert_eq!(
            normalize_lexically(Path::new("/../thing.p")),
            PathBuf::from("/thing.p")
        );
    }

    #[test]
    fn an_include_extension_is_never_a_root_file() {
        // The file is right there on the path; the extension policy is what
        // declines it (R9).
        let fs = fs_with(&["/src/shared.i"]);
        assert_eq!(
            find_unique(
                &fs,
                &dirs(&["/src"]),
                &program_path(&IndexName::new("shared.i"))
            ),
            IndexAnswer::NotFound
        );
    }

    #[test]
    fn a_run_target_with_an_unconventional_extension_is_found() {
        // `.pp` is not one of the four extensions a *walk* collects, and the author
        // wrote the path anyway. Declining to look would report a file that plainly
        // exists as absent from the workspace, which is the one claim a search must
        // not make wrongly.
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/src/util/row-count.pp"), "MESSAGE 1.");
        let paths = vec![PathBuf::from("/src")];
        assert_eq!(
            find_name(
                &fs,
                &paths,
                &IndexName::new("util/row-count.pp"),
                NameKind::Program
            ),
            IndexAnswer::Found(PathBuf::from("/src/util/row-count.pp"))
        );
    }

    #[test]
    fn an_include_fragment_is_still_never_a_run_target() {
        // The one extension the policy is about. Widening what a `RUN` target may
        // carry must not widen this.
        let mut fs = InMemoryFileSystem::new();
        fs.insert(
            PathBuf::from("/src/shared/decls.i"),
            "DEFINE VARIABLE x AS INTEGER.",
        );
        let paths = vec![PathBuf::from("/src")];
        assert_eq!(
            find_name(
                &fs,
                &paths,
                &IndexName::new("shared/decls.i"),
                NameKind::Program
            ),
            IndexAnswer::NotFound
        );
    }

    fn bare(fs: &InMemoryFileSystem, target: &str) -> IndexAnswer<PathBuf> {
        find_name(
            fs,
            &[PathBuf::from("/src")],
            &IndexName::new(target),
            NameKind::Program,
        )
    }

    #[test]
    fn a_bare_run_target_tries_p_then_w() {
        let fs = fs_with(&["/src/only-w.w", "/src/both.p", "/src/both.w"]);
        assert_eq!(
            bare(&fs, "both"),
            IndexAnswer::Found(PathBuf::from("/src/both.p"))
        );
        assert_eq!(
            bare(&fs, "only-w"),
            IndexAnswer::Found(PathBuf::from("/src/only-w.w"))
        );
        assert_eq!(bare(&fs, "neither"), IndexAnswer::NotFound);
    }

    #[test]
    fn a_bare_run_target_keeps_the_exactly_one_match_rule_per_extension() {
        let fs = fs_with(&["/a/dup.p", "/b/dup.p", "/b/dup.w"]);
        let paths = dirs(&["/a", "/b"]);
        assert_eq!(
            find_name(&fs, &paths, &IndexName::new("dup"), NameKind::Program),
            IndexAnswer::Unknowable
        );
    }

    #[test]
    fn a_bare_run_target_under_a_directory_with_a_dot_is_still_bare() {
        let fs = fs_with(&["/src/util.d/calc.p"]);
        assert_eq!(
            bare(&fs, "util.d/calc"),
            IndexAnswer::Found(PathBuf::from("/src/util.d/calc.p"))
        );
    }

    #[test]
    fn a_bare_run_target_folds_like_a_written_one() {
        let fs = fs_with(&["/src/calc-total.p"]);
        assert_eq!(
            bare(&fs, "Calc-Total"),
            IndexAnswer::Found(PathBuf::from("/src/calc-total.p"))
        );
    }

    #[test]
    fn a_target_with_an_extension_is_not_extended() {
        let fs = fs_with(&["/src/calc.p.w"]);
        assert_eq!(bare(&fs, "calc.p"), IndexAnswer::NotFound);
    }

    #[test]
    fn a_backslash_run_target_finds_the_file_under_a_directory() {
        let fs = fs_with(&["/src/util/export.p", "/src/util/other.w"]);
        let paths = dirs(&["/src"]);
        for (target, expected) in [
            ("util\\export.p", "/src/util/export.p"),
            ("Util\\Export.p", "/src/util/export.p"),
            ("util\\other", "/src/util/other.w"),
        ] {
            assert_eq!(
                find_name(&fs, &paths, &IndexName::new(target), NameKind::Program),
                IndexAnswer::Found(PathBuf::from(expected)),
                "{target}"
            );
        }
    }

    #[test]
    fn a_backslash_run_target_cannot_escape_the_include_paths() {
        let fs = fs_with(&["/outside/thing.p", "/thing.p"]);
        for target in ["..\\outside\\thing.p", "\\thing.p"] {
            assert_eq!(
                find_name(
                    &fs,
                    &dirs(&["/src"]),
                    &IndexName::new(target),
                    NameKind::Program
                ),
                IndexAnswer::NotFound,
                "{target}"
            );
        }
    }

    #[test]
    fn a_dotted_directory_and_a_leading_dot_slash_still_resolve() {
        let fs = fs_with(&["/src/b.c/p.p", "/src/sub2.p", "/src/3rd/x.p"]);
        let paths = dirs(&["/src"]);
        for (target, expected) in [
            ("b.c/p.p", "/src/b.c/p.p"),
            ("./sub2.p", "/src/sub2.p"),
            ("3rd/x.p", "/src/3rd/x.p"),
        ] {
            assert_eq!(
                find_name(&fs, &paths, &IndexName::new(target), NameKind::Program),
                IndexAnswer::Found(PathBuf::from(expected)),
                "{target}"
            );
        }
    }

    fn ci(fs: &InMemoryFileSystem, name: &str, kind: NameKind) -> IndexAnswer<PathBuf> {
        find_name_ignoring_case(
            fs,
            &dirs(&["/src"]),
            &IndexName::new(name),
            kind,
            BARE_PROGRAM_EXTENSIONS,
        )
    }

    #[test]
    fn a_third_casing_misses_the_exact_search_and_hits_the_fallback() {
        let fs = fs_with(&["/src/pkg/Util.cls", "/src/sub/Prog.p"]);
        let paths = dirs(&["/src"]);
        let class = IndexName::new("pkg.UTIL");
        let program = IndexName::new("SUB/prog.p");
        assert_eq!(
            find_name(&fs, &paths, &class, NameKind::Class),
            IndexAnswer::NotFound
        );
        assert_eq!(
            find_name(&fs, &paths, &program, NameKind::Program),
            IndexAnswer::NotFound
        );
        assert_eq!(
            ci(&fs, "pkg.UTIL", NameKind::Class),
            IndexAnswer::Found(PathBuf::from("/src/pkg/Util.cls"))
        );
        assert_eq!(
            ci(&fs, "SUB/prog.p", NameKind::Program),
            IndexAnswer::Found(PathBuf::from("/src/sub/Prog.p"))
        );
    }

    #[test]
    fn the_fallback_tries_bare_extensions_in_order() {
        let fs = fs_with(&["/src/sub/Prog.w"]);
        assert_eq!(
            ci(&fs, "SUB/prog", NameKind::Program),
            IndexAnswer::Found(PathBuf::from("/src/sub/Prog.w"))
        );
    }

    #[test]
    fn two_case_variants_are_unknowable() {
        let fs = fs_with(&["/src/sub/prog.p", "/src/SUB/Prog.p"]);
        assert_eq!(
            ci(&fs, "Sub/PROG.p", NameKind::Program),
            IndexAnswer::Unknowable
        );
    }

    #[test]
    fn the_fallback_keeps_the_include_and_escape_rules() {
        let fs = fs_with(&["/src/shared.i", "/outside/thing.p"]);
        assert_eq!(
            ci(&fs, "SHARED.i", NameKind::Program),
            IndexAnswer::NotFound
        );
        assert_eq!(
            ci(&fs, "../OUTSIDE/thing.p", NameKind::Program),
            IndexAnswer::NotFound
        );
    }
}
