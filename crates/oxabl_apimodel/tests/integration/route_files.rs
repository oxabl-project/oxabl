//! Which route files are read from disk.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_apimodel::{RouteFile, RouteFileKind, RouteProblemKind, RouteSearch, route_files};
use oxabl_workspace::{Excludes, RoutesConfig};
use tempfile::TempDir;

fn write(dir: &Path, relative: &str, text: &str) {
    let path = dir.join(relative);
    let parent = path.parent().unwrap_or(dir);
    fs::create_dir_all(parent).unwrap_or_else(|e| panic!("{e}"));
    fs::write(path, text).unwrap_or_else(|e| panic!("{e}"));
}

/// The files of `routes` in `dir`, which is also the walked workspace.
fn search(dir: &Path, routes: &RoutesConfig) -> Vec<RouteFile> {
    route_files(&RouteSearch {
        routes,
        config_dir: dir,
        walked: &[dir.to_path_buf()],
        excludes: &Excludes::default(),
    })
}

/// Each file below `dir` as (path with `/`, whether it was read).
fn listed(dir: &Path, files: &[RouteFile]) -> Vec<(String, bool)> {
    files
        .iter()
        .map(|file| {
            let below = file.path.strip_prefix(dir).unwrap_or(&file.path);
            let parts: Vec<_> = below
                .components()
                .map(|c| c.as_os_str().to_string_lossy())
                .collect();
            (parts.join("/"), file.text.is_ok())
        })
        .collect()
}

#[test]
fn a_named_directory_or_instance_replaces_the_walk() {
    let held = TempDir::new().unwrap();
    let dir = held.path();
    let deployed = "pas/webapps/shop/WEB-INF/adapters/web/api/api.handlers";
    write(dir, "src/walked.handlers", "{}");
    write(dir, "named/named.handlers", "{}");
    write(dir, deployed, "{}");
    let cases = [
        (
            RoutesConfig {
                handlers: vec![PathBuf::from("named")],
                ..RoutesConfig::default()
            },
            "named/named.handlers",
        ),
        (
            RoutesConfig {
                instances: vec![PathBuf::from("pas")],
                ..RoutesConfig::default()
            },
            deployed,
        ),
    ];
    for (routes, only) in cases {
        let files = search(dir, &routes);
        assert_eq!(listed(dir, &files), [(only.to_string(), true)]);
    }
}

#[test]
fn an_instance_gives_the_handlers_files_of_its_services() {
    let held = TempDir::new().unwrap();
    let dir = held.path();
    let web = "pas/webapps/shop/WEB-INF/adapters/web";
    write(dir, &format!("{web}/api/api.handlers"), "{}");
    write(dir, &format!("{web}/api/api.json"), "{}");
    write(dir, &format!("{web}/stray.handlers"), "{}");
    write(dir, "pas/webapps/stray.handlers", "{}");
    write(dir, "pas/webapps/static/index.handlers", "{}");
    write(dir, "pas/webapps/flat/WEB-INF", "");
    let routes = RoutesConfig {
        instances: vec![PathBuf::from("pas")],
        ..RoutesConfig::default()
    };
    let files = search(dir, &routes);
    assert_eq!(
        listed(dir, &files),
        [(format!("{web}/api/api.handlers"), true)]
    );
}

#[test]
fn route_files_are_read_up_to_their_number() {
    let held = TempDir::new().unwrap();
    let dir = held.path();
    fs::create_dir(dir.join("named")).unwrap();
    for n in 0..4096 {
        fs::write(dir.join(format!("named/{n:04}.handlers")), "").unwrap();
    }
    let routes = RoutesConfig {
        handlers: vec![PathBuf::from("named")],
        ..RoutesConfig::default()
    };
    let at_limit = search(dir, &routes);
    assert_eq!(at_limit.len(), 4096);
    assert!(at_limit.iter().all(|file| file.text.is_ok()));

    // The one file over the limit says that there are too many.
    fs::write(dir.join("named/4096.handlers"), "").unwrap();
    let over = search(dir, &routes);
    assert_eq!(over.len(), 4097);
    assert!(over[..4096].iter().all(|file| file.text.is_ok()));
    assert_eq!(over[4096].text, Err(RouteProblemKind::TooMany));
}

#[test]
fn a_route_file_is_read_up_to_its_size() {
    let held = TempDir::new().unwrap();
    let path = held.path().join("a.handlers");
    for (bytes, is_read) in [(1 << 20, true), ((1 << 20) + 1, false)] {
        fs::write(&path, " ".repeat(bytes)).unwrap();
        let file = RouteFile::read(path.clone(), RouteFileKind::Handlers);
        match file.text {
            Ok(text) => assert!(is_read && text.len() == bytes, "{bytes}"),
            Err(problem) => {
                assert!(!is_read, "{bytes}");
                assert_eq!(problem, RouteProblemKind::Unreadable);
            }
        }
    }
}
