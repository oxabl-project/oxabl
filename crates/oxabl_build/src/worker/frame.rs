//! Framing: percent-encoded, tab-separated lines that start with `OXW1`.

use super::codec::Codec;
use super::startup::StartupSpec;

pub const PREFIX: &[u8] = b"OXW1\t";
/// The longest protocol line, in bytes, without the line end.
pub const MAX_LINE: usize = 30_000;

/// Percent-encodes `%`, `TAB`, `LF`, `CR` and every byte outside `0x20..=0x7E`.
pub fn encode_field(out: &mut Vec<u8>, bytes: &[u8]) {
    for &byte in bytes {
        if (0x20..=0x7E).contains(&byte) && byte != b'%' {
            out.push(byte);
        } else {
            out.extend_from_slice(format!("%{byte:02X}").as_bytes());
        }
    }
}

fn hex(digit: u8) -> Option<u8> {
    (digit as char).to_digit(16).map(|d| d as u8)
}

/// Reverses [`encode_field`]. A raw byte outside the printable range is an error.
pub fn decode_field(field: &[u8]) -> Result<Vec<u8>, String> {
    let mut out = Vec::with_capacity(field.len());
    let mut i = 0;
    while i < field.len() {
        match field[i] {
            b'%' => {
                let value = field
                    .get(i + 1..i + 3)
                    .and_then(|pair| Some(hex(pair[0])? << 4 | hex(pair[1])?))
                    .ok_or("bad percent escape")?;
                out.push(value);
                i += 3;
            }
            byte if (0x20..=0x7E).contains(&byte) => {
                out.push(byte);
                i += 1;
            }
            byte => return Err(format!("raw byte 0x{byte:02X} in a field")),
        }
    }
    Ok(out)
}

/// A parsed protocol line: the message type and the decoded fields.
#[derive(Debug, PartialEq, Eq)]
pub struct Frame {
    pub kind: String,
    pub fields: Vec<Vec<u8>>,
}

impl Frame {
    /// Parses a line without its `LF`; a `CR` before the end is removed.
    pub fn parse(line: &[u8]) -> Result<Frame, String> {
        let line = line.strip_suffix(b"\r").unwrap_or(line);
        let rest = line.strip_prefix(PREFIX).ok_or("line has no OXW1 prefix")?;
        let mut parts = rest.split(|byte| *byte == b'\t');
        let kind = parts.next().unwrap_or_default();
        if kind.is_empty() || !kind.iter().all(|b| b.is_ascii_uppercase() || *b == b'-') {
            return Err("bad message type".into());
        }
        let fields = parts.map(decode_field).collect::<Result<Vec<_>, _>>()?;
        Ok(Frame {
            kind: String::from_utf8_lossy(kind).into_owned(),
            fields,
        })
    }
}

/// A message from oxabl to the worker.
#[derive(Debug)]
pub enum Request<'a> {
    /// `startup` is the program the worker runs before it answers.
    Hello {
        token: &'a str,
        startup: Option<&'a StartupSpec>,
    },
    Schema {
        ldb: &'a str,
        part: usize,
        parts: usize,
    },
    RawDigest {
        ldb: &'a str,
        part: usize,
        parts: usize,
        buckets: usize,
    },
    Fingerprint {
        ldb: &'a str,
    },
    /// The time stamp of each table of one database.
    Stamps {
        ldb: &'a str,
    },
    Hash {
        id: u64,
        path: &'a str,
    },
    HashSet {
        id: u64,
        paths: &'a [String],
    },
    /// Lists the files below a worker-side directory.
    HashTree {
        id: u64,
        path: &'a str,
        limit: u64,
        depth: u64,
    },
    Ping {
        n: u64,
    },
    Propath {
        id: u64,
        entries: &'a [String],
    },
    Options {
        id: u64,
        pairs: &'a [(String, String)],
    },
    Compile(&'a CompileRequest<'a>),
    View(&'a ViewRequest<'a>),
    /// Names the scratch databases this worker may load a `.df` file into,
    /// each by its logical name and path. Only a worker that `oxabl build`
    /// started with the scratch command gets it.
    Scratch {
        id: u64,
        pairs: &'a [(String, String)],
    },
    /// Dumps the schema of one connected database to a worker-side `.df` file.
    DumpDf {
        req: u64,
        ldb: &'a str,
        file: &'a str,
    },
    /// Loads a worker-side `.df` file into the scratch database.
    LoadDf {
        req: u64,
        ldb: &'a str,
        file: &'a str,
    },
    Quit,
}

/// One `COMPILE` request with its `UNIT` lines.
#[derive(Debug)]
pub struct CompileRequest<'a> {
    pub req: u64,
    pub propath: u64,
    pub options: u64,
    /// The stage directory as the worker sees it.
    pub stage: &'a str,
    /// `none`, `xref` or `xref-xml`.
    pub xref: &'a str,
    pub debug_list: bool,
    pub listing: bool,
    /// The compile names, in compile order.
    pub units: &'a [String],
}

/// One `VIEW` request: a compile that makes a view of one unit and no r-code.
#[derive(Debug)]
pub struct ViewRequest<'a> {
    pub req: u64,
    pub propath: u64,
    pub options: u64,
    /// The stage directory as the worker sees it.
    pub stage: &'a str,
    /// `listing`, `debug-list`, `xref`, `xref-xml`, `preprocess` or `syntax`.
    pub kind: &'a str,
    /// The compile name of the unit.
    pub unit: &'a str,
}

fn line(kind: &str, fields: &[Vec<u8>]) -> Result<Vec<u8>, String> {
    let mut out = PREFIX.to_vec();
    out.extend_from_slice(kind.as_bytes());
    for field in fields {
        out.push(b'\t');
        encode_field(&mut out, field);
    }
    if out.len() > MAX_LINE {
        return Err(format!("a {kind} line would be {} bytes long", out.len()));
    }
    out.push(b'\n');
    Ok(out)
}

/// `COMPILE` and its `UNIT` lines.
fn compile_lines(request: &CompileRequest<'_>, codec: &Codec) -> Result<Vec<Vec<u8>>, String> {
    let text = |value: &str| codec.encode(value);
    let number = |value: u64| value.to_string().into_bytes();
    let flag = |value: bool| number(u64::from(value));
    let mut lines = vec![line(
        "COMPILE",
        &[
            number(request.req),
            number(request.propath),
            number(request.options),
            text(request.stage)?,
            text(request.xref)?,
            flag(request.debug_list),
            flag(request.listing),
            number(request.units.len() as u64),
        ],
    )?];
    for unit in request.units {
        lines.push(line("UNIT", &[number(request.req), text(unit)?])?);
    }
    Ok(lines)
}

/// The line of a `VIEW` request.
fn view_lines(request: &ViewRequest<'_>, codec: &Codec) -> Result<Vec<Vec<u8>>, String> {
    let text = |value: &str| codec.encode(value);
    let number = |value: u64| value.to_string().into_bytes();
    Ok(vec![line(
        "VIEW",
        &[
            number(request.req),
            number(request.propath),
            number(request.options),
            text(request.stage)?,
            text(request.kind)?,
            text(request.unit)?,
        ],
    )?])
}

/// `HASHSET` and its `PATH` lines.
fn hash_set_lines(id: u64, paths: &[String], codec: &Codec) -> Result<Vec<Vec<u8>>, String> {
    let mut lines = vec![line(
        "HASHSET",
        &[
            id.to_string().into_bytes(),
            paths.len().to_string().into_bytes(),
        ],
    )?];
    for path in paths {
        lines.push(line(
            "PATH",
            &[id.to_string().into_bytes(), codec.encode(path)?],
        )?);
    }
    Ok(lines)
}

/// The version of the protocol that oxabl and its worker program speak.
pub(super) const PROTOCOL_VERSION: &str = "2";

/// The line of a `HELLO` request.
fn hello_lines(
    token: &str,
    startup: Option<&StartupSpec>,
    codec: &Codec,
) -> Result<Vec<Vec<u8>>, String> {
    let mut fields = vec![PROTOCOL_VERSION.as_bytes().to_vec(), codec.encode(token)?];
    if let Some(startup) = startup {
        fields.push(codec.encode(&startup.path)?);
        fields.push(codec.encode(&startup.dir)?);
        for entry in &startup.propath {
            fields.push(codec.encode(entry)?);
        }
    }
    Ok(vec![line("HELLO", &fields)?])
}

impl Request<'_> {
    /// The lines to write, each ending in `LF`.
    pub fn lines(&self, codec: &Codec) -> Result<Vec<Vec<u8>>, String> {
        let text = |value: &str| codec.encode(value);
        let number = |value: u64| value.to_string().into_bytes();
        match self {
            Request::Hello { token, startup } => hello_lines(token, *startup, codec),
            Request::Schema { ldb, part, parts } => Ok(vec![line(
                "SCHEMA",
                &[text(ldb)?, number(*part as u64), number(*parts as u64)],
            )?]),
            Request::RawDigest {
                ldb,
                part,
                parts,
                buckets,
            } => Ok(vec![line(
                "RAWDIGEST",
                &[
                    text(ldb)?,
                    number(*part as u64),
                    number(*parts as u64),
                    number(*buckets as u64),
                ],
            )?]),
            Request::Fingerprint { ldb } => Ok(vec![line("FINGERPRINT", &[text(ldb)?])?]),
            Request::Stamps { ldb } => Ok(vec![line("STAMPS", &[text(ldb)?])?]),
            Request::Hash { id, path } => Ok(vec![line("HASH", &[number(*id), text(path)?])?]),
            Request::HashSet { id, paths } => hash_set_lines(*id, paths, codec),
            Request::HashTree {
                id,
                path,
                limit,
                depth,
            } => hash_tree_lines([*id, *limit, *depth], path, codec),
            Request::Ping { n } => Ok(vec![line("PING", &[number(*n)])?]),
            Request::Propath { id, entries } => {
                let mut fields = vec![number(*id)];
                for entry in *entries {
                    fields.push(text(entry)?);
                }
                Ok(vec![line("PROPATH", &fields)?])
            }
            Request::Options { id, pairs } => {
                let mut fields = vec![number(*id)];
                for (name, value) in *pairs {
                    fields.push(text(&format!("{name}={value}"))?);
                }
                Ok(vec![line("OPTIONS", &fields)?])
            }
            Request::Compile(request) => compile_lines(request, codec),
            Request::View(request) => view_lines(request, codec),
            Request::Scratch { id, pairs } => {
                let mut fields = vec![number(*id)];
                for (ldb, path) in pairs.iter() {
                    fields.push(text(ldb)?);
                    fields.push(text(path)?);
                }
                Ok(vec![line("SCRATCH", &fields)?])
            }
            Request::DumpDf { req, ldb, file } => Ok(vec![line(
                "DUMPDF",
                &[number(*req), text(ldb)?, text(file)?],
            )?]),
            Request::LoadDf { req, ldb, file } => Ok(vec![line(
                "LOADDF",
                &[number(*req), text(ldb)?, text(file)?],
            )?]),
            Request::Quit => Ok(vec![line("QUIT", &[])?]),
        }
    }
}

/// The `HASHTREE` line; `numbers` are the id, the limit and the depth.
fn hash_tree_lines(numbers: [u64; 3], path: &str, codec: &Codec) -> Result<Vec<Vec<u8>>, String> {
    let [id, limit, depth] = numbers.map(|value| value.to_string().into_bytes());
    Ok(vec![line(
        "HASHTREE",
        &[id, codec.encode(path)?, limit, depth],
    )?])
}

/// A message from the worker to oxabl, with text fields still as bytes.
#[derive(Debug, PartialEq, Eq)]
pub enum Reply {
    Hello {
        version: String,
        token: String,
    },
    /// The startup program was copied and hashed, and now runs: the size and
    /// the SHA-256 of the bytes that run.
    StartupBegin {
        size: String,
        sha256: String,
    },
    /// The startup program failed or was not found. `codepage` is the
    /// worker's `-cpinternal`, which `text` is in.
    StartupFailed {
        codepage: String,
        text: Vec<u8>,
    },
    Env {
        name: String,
        value: Vec<u8>,
    },
    Db {
        number: String,
        ldb: Vec<u8>,
        dbtype: Vec<u8>,
        aliases: Vec<u8>,
    },
    EnvEnd {
        count: String,
    },
    Fprint {
        ldb: Vec<u8>,
        guid: Vec<u8>,
        stamp: Vec<u8>,
    },
    Sent {
        ldb: Vec<u8>,
        kind: String,
        name: Vec<u8>,
        records: String,
        sha256: String,
        /// The number of `NAME` lines that came for this entry.
        names: String,
    },
    /// A piece of one name or ABL text of a table, before the table's `SENT`.
    Name {
        ldb: Vec<u8>,
        table: Vec<u8>,
        kind: String,
        /// `1` while the next line goes on with the same text.
        more: String,
        text: Vec<u8>,
    },
    /// One time stamp of an answer to `STAMPS`.
    Stamp {
        value: String,
    },
    StampsEnd {
        ldb: Vec<u8>,
        count: String,
    },
    SchemaEnd {
        ldb: Vec<u8>,
        entries: String,
        tables: String,
    },
    Raw {
        ldb: Vec<u8>,
        piece: String,
        low: String,
        high: String,
        rows: String,
        sha256: String,
    },
    RawEnd {
        ldb: Vec<u8>,
        pieces: String,
        files: String,
        physical: Vec<u8>,
    },
    Hashed {
        id: String,
        kind: String,
        size: String,
        sha256: String,
    },
    HashsetDone {
        id: String,
        sha256: String,
    },
    /// The head of a `HASHTREE` answer: `kind` is `tree` (then `count`
    /// `TREE-FILE` lines follow), `none`, `limit` or `deep`. `now` is the worker's
    /// clock in the frame of the modification times of the lines.
    Tree {
        id: String,
        kind: String,
        count: String,
        now: String,
    },
    TreeFile {
        id: String,
        path: Vec<u8>,
        size: String,
        modified: String,
    },
    Pong {
        n: String,
    },
    Ok {
        id: String,
    },
    Msg(Box<Message>),
    Done {
        req: String,
        name: Vec<u8>,
        status: String,
        ms: String,
        messages: String,
    },
    End {
        req: String,
    },
    /// A `DUMPDF` worked: the size of the file it wrote.
    Dumped {
        req: String,
        ldb: Vec<u8>,
        bytes: String,
    },
    /// A `DUMPDF` or `LOADDF` that did not run: the reason.
    Failed {
        req: String,
        text: Vec<u8>,
    },
    /// A `LOADDF` worked.
    Loaded {
        req: String,
    },
    /// A `LOADDF` ran and the load reported errors: the text of the error file.
    LoadErr {
        req: String,
        text: Vec<u8>,
    },
    Bye,
    Error {
        text: Vec<u8>,
    },
}

/// One compiler message, with text fields still as bytes.
#[derive(Debug, PartialEq, Eq)]
pub struct Message {
    pub req: String,
    pub name: Vec<u8>,
    pub kind: String,
    pub number: String,
    pub file: Vec<u8>,
    pub row: String,
    pub column: String,
    pub text: Vec<u8>,
}

/// The `STARTUP` line: `begin <size> <sha256>` or `failed <codepage> <text>`.
fn startup_reply(fields: &mut Vec<Vec<u8>>) -> Result<Reply, String> {
    let [state, first, second] =
        std::mem::take(fields)
            .try_into()
            .map_err(|fields: Vec<Vec<u8>>| {
                format!("STARTUP has {} fields, expected 3", fields.len())
            })?;
    match ascii(&state)?.as_str() {
        "begin" => Ok(Reply::StartupBegin {
            size: ascii(&first)?,
            sha256: ascii(&second)?,
        }),
        "failed" => Ok(Reply::StartupFailed {
            codepage: ascii(&first)?,
            text: second,
        }),
        other => Err(format!("STARTUP has the unknown state `{other}`")),
    }
}

fn ascii(field: &[u8]) -> Result<String, String> {
    if field.is_ascii() {
        Ok(String::from_utf8_lossy(field).into_owned())
    } else {
        Err("a non-ASCII byte in a field that must be ASCII".into())
    }
}

impl Reply {
    /// Maps a frame onto a reply, checking the field count of its type.
    pub fn from_frame(frame: Frame) -> Result<Reply, String> {
        let Frame { kind, mut fields } = frame;
        let expect = |count: usize, fields: &Vec<Vec<u8>>| {
            if fields.len() == count {
                Ok(())
            } else {
                Err(format!(
                    "{kind} has {} fields, expected {count}",
                    fields.len()
                ))
            }
        };
        let take = |fields: &mut Vec<Vec<u8>>| fields.remove(0);
        match kind.as_str() {
            "HELLO" => {
                expect(2, &fields)?;
                Ok(Reply::Hello {
                    version: ascii(&take(&mut fields))?,
                    token: ascii(&take(&mut fields))?,
                })
            }
            "STARTUP" => startup_reply(&mut fields),
            "ENV" => {
                expect(2, &fields)?;
                Ok(Reply::Env {
                    name: ascii(&take(&mut fields))?,
                    value: take(&mut fields),
                })
            }
            "DB" => {
                expect(4, &fields)?;
                Ok(Reply::Db {
                    number: ascii(&take(&mut fields))?,
                    ldb: take(&mut fields),
                    dbtype: take(&mut fields),
                    aliases: take(&mut fields),
                })
            }
            "ENV-END" => {
                expect(1, &fields)?;
                Ok(Reply::EnvEnd {
                    count: ascii(&take(&mut fields))?,
                })
            }
            "FPRINT" => {
                expect(3, &fields)?;
                Ok(Reply::Fprint {
                    ldb: take(&mut fields),
                    guid: take(&mut fields),
                    stamp: take(&mut fields),
                })
            }
            "NAME" => {
                expect(5, &fields)?;
                Ok(Reply::Name {
                    ldb: take(&mut fields),
                    table: take(&mut fields),
                    kind: ascii(&take(&mut fields))?,
                    more: ascii(&take(&mut fields))?,
                    text: take(&mut fields),
                })
            }
            "SENT" => {
                expect(6, &fields)?;
                Ok(Reply::Sent {
                    ldb: take(&mut fields),
                    kind: ascii(&take(&mut fields))?,
                    name: take(&mut fields),
                    records: ascii(&take(&mut fields))?,
                    sha256: ascii(&take(&mut fields))?,
                    names: ascii(&take(&mut fields))?,
                })
            }
            "STAMP" => {
                expect(1, &fields)?;
                Ok(Reply::Stamp {
                    value: ascii(&take(&mut fields))?,
                })
            }
            "STAMPS-END" => {
                expect(2, &fields)?;
                Ok(Reply::StampsEnd {
                    ldb: take(&mut fields),
                    count: ascii(&take(&mut fields))?,
                })
            }
            "SCHEMA-END" => {
                expect(3, &fields)?;
                Ok(Reply::SchemaEnd {
                    ldb: take(&mut fields),
                    entries: ascii(&take(&mut fields))?,
                    tables: ascii(&take(&mut fields))?,
                })
            }
            "RAW" => {
                expect(6, &fields)?;
                Ok(Reply::Raw {
                    ldb: take(&mut fields),
                    piece: ascii(&take(&mut fields))?,
                    low: ascii(&take(&mut fields))?,
                    high: ascii(&take(&mut fields))?,
                    rows: ascii(&take(&mut fields))?,
                    sha256: ascii(&take(&mut fields))?,
                })
            }
            "RAW-END" => {
                expect(4, &fields)?;
                Ok(Reply::RawEnd {
                    ldb: take(&mut fields),
                    pieces: ascii(&take(&mut fields))?,
                    files: ascii(&take(&mut fields))?,
                    physical: take(&mut fields),
                })
            }
            "HASHED" => {
                expect(4, &fields)?;
                Ok(Reply::Hashed {
                    id: ascii(&take(&mut fields))?,
                    kind: ascii(&take(&mut fields))?,
                    size: ascii(&take(&mut fields))?,
                    sha256: ascii(&take(&mut fields))?,
                })
            }
            "HASHSET-DONE" => {
                expect(2, &fields)?;
                Ok(Reply::HashsetDone {
                    id: ascii(&take(&mut fields))?,
                    sha256: ascii(&take(&mut fields))?,
                })
            }
            "TREE" => {
                expect(4, &fields)?;
                Ok(Reply::Tree {
                    id: ascii(&take(&mut fields))?,
                    kind: ascii(&take(&mut fields))?,
                    count: ascii(&take(&mut fields))?,
                    now: ascii(&take(&mut fields))?,
                })
            }
            "TREE-FILE" => {
                expect(4, &fields)?;
                Ok(Reply::TreeFile {
                    id: ascii(&take(&mut fields))?,
                    path: take(&mut fields),
                    size: ascii(&take(&mut fields))?,
                    modified: ascii(&take(&mut fields))?,
                })
            }
            "PONG" => {
                expect(1, &fields)?;
                Ok(Reply::Pong {
                    n: ascii(&take(&mut fields))?,
                })
            }
            "OK" => {
                expect(1, &fields)?;
                Ok(Reply::Ok {
                    id: ascii(&take(&mut fields))?,
                })
            }
            "MSG" => {
                expect(8, &fields)?;
                Ok(Reply::Msg(Box::new(Message {
                    req: ascii(&take(&mut fields))?,
                    name: take(&mut fields),
                    kind: ascii(&take(&mut fields))?,
                    number: ascii(&take(&mut fields))?,
                    file: take(&mut fields),
                    row: ascii(&take(&mut fields))?,
                    column: ascii(&take(&mut fields))?,
                    text: take(&mut fields),
                })))
            }
            "DONE" => {
                expect(5, &fields)?;
                Ok(Reply::Done {
                    req: ascii(&take(&mut fields))?,
                    name: take(&mut fields),
                    status: ascii(&take(&mut fields))?,
                    ms: ascii(&take(&mut fields))?,
                    messages: ascii(&take(&mut fields))?,
                })
            }
            "END" => {
                expect(1, &fields)?;
                Ok(Reply::End {
                    req: ascii(&take(&mut fields))?,
                })
            }
            "DUMPED" => {
                expect(3, &fields)?;
                Ok(Reply::Dumped {
                    req: ascii(&take(&mut fields))?,
                    ldb: take(&mut fields),
                    bytes: ascii(&take(&mut fields))?,
                })
            }
            "FAILED" => {
                expect(2, &fields)?;
                Ok(Reply::Failed {
                    req: ascii(&take(&mut fields))?,
                    text: take(&mut fields),
                })
            }
            "LOADED" => {
                expect(1, &fields)?;
                Ok(Reply::Loaded {
                    req: ascii(&take(&mut fields))?,
                })
            }
            "LOADERR" => {
                expect(2, &fields)?;
                Ok(Reply::LoadErr {
                    req: ascii(&take(&mut fields))?,
                    text: take(&mut fields),
                })
            }
            "BYE" => {
                expect(0, &fields)?;
                Ok(Reply::Bye)
            }
            "ERROR" => {
                expect(1, &fields)?;
                Ok(Reply::Error {
                    text: take(&mut fields),
                })
            }
            other => Err(format!("unexpected message type {other}")),
        }
    }
}
