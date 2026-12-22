//! A fake GitHub on a loopback port: the tag list, the release and the
//! assets that `oxabl self-update` and `scripts/install.sh` read.

#![allow(dead_code)]

use std::collections::HashMap;
use std::io::{Read, Write};
use std::net::TcpListener;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use sha2::{Digest, Sha256};

pub const ASSET: &str = "oxabl-x86_64-unknown-linux-musl";
pub const WINDOWS_ASSET: &str = "oxabl-x86_64-pc-windows-msvc.zip";
pub const INSTALLED: &str = env!("CARGO_PKG_VERSION");

pub enum Reply {
    Ok(Vec<u8>),
    Status(u16),
    /// A body and a `Link` header.
    Linked(Vec<u8>, String),
    /// Waits, then answers 500.
    Stall(Duration),
    /// Answers 500 when the test sets the flag, to a client that is still there.
    Held(Arc<AtomicBool>),
    /// Answers 302 with this `Location`.
    Redirect(String),
}

pub type Routes = Arc<Mutex<HashMap<String, Reply>>>;

pub struct Server {
    pub port: u16,
    routes: Routes,
    requests: Arc<Mutex<Vec<String>>>,
    held: Arc<Mutex<Vec<Held>>>,
}

/// How a held request ended.
#[derive(Debug, PartialEq, Eq)]
pub enum Held {
    Answered,
    ClientGone,
}

impl Server {
    pub fn start() -> Server {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        let routes: Routes = Arc::default();
        let requests: Arc<Mutex<Vec<String>>> = Arc::default();
        let held: Arc<Mutex<Vec<Held>>> = Arc::default();
        let (served, log, ends) = (routes.clone(), requests.clone(), held.clone());
        std::thread::spawn(move || {
            for stream in listener.incoming().flatten() {
                let (served, log, ends) = (served.clone(), log.clone(), ends.clone());
                std::thread::spawn(move || answer(stream, &served, &log, &ends));
            }
        });
        Server {
            port,
            routes,
            requests,
            held,
        }
    }

    pub fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port)
    }

    pub fn route(&self, path: &str, reply: Reply) {
        self.routes.lock().unwrap().insert(path.to_string(), reply);
    }

    pub fn requests(&self) -> Vec<String> {
        self.requests.lock().unwrap().clone()
    }

    /// How each held request ended, in the order of their ends.
    pub fn held(&self) -> std::sync::MutexGuard<'_, Vec<Held>> {
        self.held.lock().unwrap()
    }

    /// A complete release `version` whose binary is `body`; `digest` replaces
    /// the true SHA-256 when it is given.
    pub fn release(&self, version: &str, body: &[u8], digest: Option<&str>) {
        self.release_asset(ASSET, version, body, digest);
    }

    /// Like [`Server::release`], for the asset of another target.
    pub fn release_asset(&self, asset: &str, version: &str, body: &[u8], digest: Option<&str>) {
        self.tags(&[
            &format!("refs/tags/oxabl-v{INSTALLED}"),
            &format!("refs/tags/oxabl-v{version}"),
        ]);
        let digest = digest.map_or_else(|| hex(body), str::to_string);
        self.route(&format!("/dl/{asset}"), Reply::Ok(body.to_vec()));
        self.route(
            &format!("/dl/{asset}.sha256"),
            Reply::Ok(format!("{digest}  {asset}\n").into_bytes()),
        );
        self.release_json(version, false, false, &[asset, &format!("{asset}.sha256")]);
    }

    pub fn tags(&self, refs: &[&str]) {
        let list: Vec<String> = refs
            .iter()
            .map(|r| format!("{{\"ref\":\"{r}\"}}"))
            .collect();
        self.route(
            "/repos/oxabl-project/oxabl/git/matching-refs/tags/oxabl-v",
            Reply::Ok(format!("[{}]", list.join(",")).into_bytes()),
        );
    }

    pub fn release_json(&self, version: &str, draft: bool, prerelease: bool, assets: &[&str]) {
        let assets: Vec<String> = assets
            .iter()
            .map(|name| {
                format!(
                    "{{\"name\":\"{name}\",\"browser_download_url\":\"{}/dl/{name}\"}}",
                    self.url()
                )
            })
            .collect();
        self.route(
            &format!("/repos/oxabl-project/oxabl/releases/tags/oxabl-v{version}"),
            Reply::Ok(
                format!(
                    "{{\"draft\":{draft},\"prerelease\":{prerelease},\"assets\":[{}]}}",
                    assets.join(",")
                )
                .into_bytes(),
            ),
        );
    }
}

pub fn hex(bytes: &[u8]) -> String {
    Sha256::digest(bytes)
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect()
}

fn answer(
    mut stream: std::net::TcpStream,
    routes: &Routes,
    log: &Arc<Mutex<Vec<String>>>,
    ends: &Arc<Mutex<Vec<Held>>>,
) {
    let mut request = Vec::new();
    let mut buffer = [0u8; 1024];
    while !request.windows(4).any(|w| w == b"\r\n\r\n") {
        match stream.read(&mut buffer) {
            Ok(0) | Err(_) => return,
            Ok(n) => request.extend_from_slice(&buffer[..n]),
        }
    }
    let text = String::from_utf8_lossy(&request).into_owned();
    let target = text.split_whitespace().nth(1).unwrap_or("/");
    let path = target.split('?').next().unwrap_or(target).to_string();
    log.lock().unwrap().push(path.clone());
    let stall = match routes.lock().unwrap().get(&path) {
        Some(Reply::Stall(wait)) => Some(*wait),
        _ => None,
    };
    if let Some(wait) = stall {
        std::thread::sleep(wait);
    }
    let gate = match routes.lock().unwrap().get(&path) {
        Some(Reply::Held(gate)) => Some(gate.clone()),
        _ => None,
    };
    if let Some(gate) = gate {
        let end = hold(&stream, &gate);
        ends.lock().unwrap().push(end);
    }
    let (status, body) = match routes.lock().unwrap().get(&path) {
        Some(Reply::Ok(body) | Reply::Linked(body, _)) => (200, body.clone()),
        Some(Reply::Status(code)) => (*code, Vec::new()),
        Some(Reply::Stall(_) | Reply::Held(_)) => (500, Vec::new()),
        Some(Reply::Redirect(_)) => (302, Vec::new()),
        None => (404, Vec::new()),
    };
    let link = match routes.lock().unwrap().get(&path) {
        Some(Reply::Linked(_, link)) => format!("Link: {link}\r\n"),
        Some(Reply::Redirect(to)) => format!("Location: {to}\r\n"),
        _ => String::new(),
    };
    let head = format!(
        "HTTP/1.1 {status} X\r\nContent-Length: {}\r\n{link}Connection: close\r\n\r\n",
        body.len()
    );
    let _ = stream.write_all(head.as_bytes());
    let _ = stream.write_all(&body);
}

/// Waits for `gate`. The client is looked at before the gate, so a client that left
/// before the test set it is never taken for one that waited.
fn hold(stream: &std::net::TcpStream, gate: &AtomicBool) -> Held {
    stream.set_nonblocking(true).unwrap();
    loop {
        let gone = match stream.peek(&mut [0]) {
            Ok(read) => read == 0,
            Err(error) => error.kind() != std::io::ErrorKind::WouldBlock,
        };
        if gone {
            return Held::ClientGone;
        }
        if gate.load(Ordering::SeqCst) {
            stream.set_nonblocking(false).unwrap();
            return Held::Answered;
        }
        std::thread::sleep(Duration::from_millis(5));
    }
}
