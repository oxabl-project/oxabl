//! A zip writer for tests: one stored or deflated member per file, with the
//! sizes in the central directory only (as a streaming writer leaves them) and
//! a Unix mode in the attributes. It shares nothing with the reader under test.

#![allow(dead_code)]

use std::io::Write;

pub const STORED: u16 = 0;
pub const DEFLATED: u16 = 8;

pub struct Member<'a> {
    pub name: &'a str,
    pub body: &'a [u8],
    pub method: u16,
    pub mode: u32,
}

impl<'a> Member<'a> {
    pub fn new(name: &'a str, body: &'a [u8], method: u16) -> Member<'a> {
        Member {
            name,
            body,
            method,
            mode: 0o755,
        }
    }
}

pub fn build(members: &[Member<'_>]) -> Vec<u8> {
    let mut out = Vec::new();
    let mut central = Vec::new();
    for member in members {
        let packed = if member.method == DEFLATED {
            let mut encoder =
                flate2::write::DeflateEncoder::new(Vec::new(), flate2::Compression::default());
            encoder.write_all(member.body).unwrap();
            encoder.finish().unwrap()
        } else {
            member.body.to_vec()
        };
        let crc = crc32fast::hash(member.body);
        let local = out.len() as u32;
        let name = member.name.as_bytes();
        // Local header: signature, version, flags (a data descriptor), method,
        // time and date, three zeros that the central directory fills in.
        out.extend_from_slice(&0x0403_4b50u32.to_le_bytes());
        out.extend_from_slice(&[20, 0, 8, 0]);
        out.extend_from_slice(&member.method.to_le_bytes());
        out.extend_from_slice(&[0; 4]);
        out.extend_from_slice(&[0; 12]);
        out.extend_from_slice(&(name.len() as u16).to_le_bytes());
        out.extend_from_slice(&[0, 0]);
        out.extend_from_slice(name);
        out.extend_from_slice(&packed);
        // Central header: made by Unix, version 2.0, flags, method, time and date.
        central.extend_from_slice(&0x0201_4b50u32.to_le_bytes());
        central.extend_from_slice(&[20, 3, 20, 0, 8, 0]);
        central.extend_from_slice(&member.method.to_le_bytes());
        central.extend_from_slice(&[0; 4]);
        central.extend_from_slice(&crc.to_le_bytes());
        central.extend_from_slice(&(packed.len() as u32).to_le_bytes());
        central.extend_from_slice(&(member.body.len() as u32).to_le_bytes());
        central.extend_from_slice(&(name.len() as u16).to_le_bytes());
        // Extra, comment, disk, internal attributes: none.
        central.extend_from_slice(&[0; 8]);
        central.extend_from_slice(&(member.mode << 16).to_le_bytes());
        central.extend_from_slice(&local.to_le_bytes());
        central.extend_from_slice(name);
    }
    let directory = out.len() as u32;
    out.extend_from_slice(&central);
    out.extend_from_slice(&0x0605_4b50u32.to_le_bytes());
    out.extend_from_slice(&[0; 4]);
    out.extend_from_slice(&(members.len() as u16).to_le_bytes());
    out.extend_from_slice(&(members.len() as u16).to_le_bytes());
    out.extend_from_slice(&(central.len() as u32).to_le_bytes());
    out.extend_from_slice(&directory.to_le_bytes());
    out.extend_from_slice(&[0, 0]);
    out
}
