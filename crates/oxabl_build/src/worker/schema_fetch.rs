//! Reading the schema image of one database: one hashed entry per table.

use std::time::Instant;

use super::error::WorkerError;
use super::frame::{Reply, Request};
use super::session::Session;
use crate::key::{SchemaEntry, SchemaPart};
use crate::schema_use::TableNames;

fn protocol(message: String) -> WorkerError {
    WorkerError::Protocol(message)
}

fn is_sha256(text: &str) -> bool {
    text.len() == 64
        && text
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

/// The `NAME` lines that came for the table whose `SENT` is next.
#[derive(Default)]
struct Pending {
    names: TableNames,
    lines: u64,
    /// A text that the next line goes on with.
    open: Option<String>,
}

impl Pending {
    fn add(&mut self, kind: &str, more: &str, text: String) -> Result<(), String> {
        let more = match more {
            "0" => false,
            "1" => true,
            other => return Err(format!("bad mark `{other}` of a `NAME` line")),
        };
        self.lines += 1;
        let mut whole = self.open.take().unwrap_or_default();
        whole.push_str(&text);
        if more && kind == "text" {
            self.open = Some(whole);
            return Ok(());
        }
        match kind {
            "field" if !more => self.names.fields.push(whole),
            "text" => self.names.expressions.push(whole),
            _ => return Err(format!("bad `NAME` line of kind `{kind}`")),
        }
        Ok(())
    }
}

/// The names of the entry `kind name`, whose `SENT` says `lines` lines came.
fn names_of(
    pending: Option<Pending>,
    kind: &str,
    name: &str,
    lines: &str,
) -> Result<Option<TableNames>, String> {
    let lines: u64 = lines
        .parse()
        .map_err(|_| format!("bad name count `{lines}`"))?;
    let pending = pending.unwrap_or_default();
    if pending.lines != lines {
        return Err(format!(
            "`{kind} {name}` says {lines} names; oxabl read {}",
            pending.lines
        ));
    }
    if pending.open.is_some() {
        return Err(format!("a text of `{name}` has no end"));
    }
    if kind != "table" {
        return match lines {
            0 => Ok(None),
            _ => Err(format!("`{kind} {name}` has names")),
        };
    }
    if lines > 0 && pending.names.name != name {
        return Err(format!(
            "names of `{}` before the entry of `{name}`",
            pending.names.name
        ));
    }
    Ok(Some(TableNames {
        name: name.to_string(),
        ..pending.names
    }))
}

/// The entry of one `SENT` line.
fn entry(kind: String, name: String, records: &str, sha256: String) -> Result<SchemaEntry, String> {
    let named = match kind.as_str() {
        "db" | "system" => name.is_empty(),
        "table" | "sequence" => !name.is_empty(),
        _ => false,
    };
    if !named {
        return Err(format!("bad entry `{kind} {name}`"));
    }
    if !is_sha256(&sha256) {
        return Err(format!("bad hash `{sha256}` for `{kind} {name}`"));
    }
    let records: u64 = records
        .parse()
        .map_err(|_| format!("bad record count `{records}`"))?;
    Ok(SchemaEntry {
        kind,
        name,
        records,
        sha256,
    })
}

/// What came so far of one share.
#[derive(Default)]
struct Share {
    entries: Vec<SchemaEntry>,
    names: Vec<TableNames>,
    pending: Option<Pending>,
}

impl Share {
    fn add_name(
        &mut self,
        table: String,
        kind: &str,
        more: &str,
        text: String,
    ) -> Result<(), String> {
        let pending = self.pending.get_or_insert_default();
        if pending.lines == 0 {
            pending.names.name = table;
        } else if pending.names.name != table {
            return Err(format!(
                "names of `{table}` before the entry of `{}`",
                pending.names.name
            ));
        }
        pending.add(kind, more, text)
    }

    /// An entry, after the `lines` names that its `SENT` counts.
    fn add_entry(&mut self, entry: SchemaEntry, lines: &str) -> Result<(), String> {
        let SchemaEntry { kind, name, .. } = &entry;
        if self
            .entries
            .iter()
            .any(|e| e.kind == *kind && e.name == *name)
        {
            return Err(format!("entry `{kind} {name}` appears twice"));
        }
        self.names
            .extend(names_of(self.pending.take(), kind, name, lines)?);
        self.entries.push(entry);
        Ok(())
    }

    /// The share that `SCHEMA-END` closes.
    fn end(self, part: usize, total: &str, tables: &str) -> Result<SchemaPart, String> {
        if total != self.entries.len().to_string() {
            return Err(format!(
                "SCHEMA-END says {total} entries; oxabl read {}",
                self.entries.len()
            ));
        }
        let tables: usize = tables
            .parse()
            .map_err(|_| format!("bad table count `{tables}`"))?;
        if let Some(pending) = self.pending {
            return Err(format!("names of `{}` with no entry", pending.names.name));
        }
        Ok(SchemaPart {
            part,
            entries: self.entries,
            names: self.names,
            tables,
        })
    }
}

/// Sends `SCHEMA <ldb> <part> <parts>` and collects the entries of that share. An entry twice, a bad
/// hash, an entry of another database, a lost `NAME` line or a total that differs from
/// `SCHEMA-END` is a protocol error.
pub fn fetch(
    session: &mut Session,
    ldb: &str,
    part: usize,
    parts: usize,
    deadline: Instant,
) -> Result<SchemaPart, WorkerError> {
    session.send(&Request::Schema { ldb, part, parts })?;
    let codec = session.codec;
    let mut share = Share::default();
    let same = |got: &[u8]| match codec.decode(got) {
        Ok(got) if got == ldb => Ok(()),
        Ok(_) => Err(protocol(format!("a line for another database than {ldb}"))),
        Err(error) => Err(protocol(error)),
    };
    let decode = |bytes: &[u8]| codec.decode(bytes).map_err(protocol);
    loop {
        match session.recv(deadline)? {
            Reply::Name {
                ldb: got,
                table,
                kind,
                more,
                text,
            } => {
                same(&got)?;
                let table = decode(&table)?;
                let text = decode(&text)?;
                share
                    .add_name(table, &kind, &more, text)
                    .map_err(protocol)?;
            }
            Reply::Sent {
                ldb: got,
                kind,
                name,
                records,
                sha256,
                names,
            } => {
                same(&got)?;
                let entry = entry(kind, decode(&name)?, &records, sha256).map_err(protocol)?;
                share.add_entry(entry, &names).map_err(protocol)?;
            }
            Reply::SchemaEnd {
                ldb: got,
                entries,
                tables,
            } => {
                same(&got)?;
                return share.end(part, &entries, &tables).map_err(protocol);
            }
            other => return Err(protocol(format!("unexpected {other:?} in a schema image"))),
        }
    }
}
