// Reads one file from a zip archive: the `oxabl.exe` of the Windows release
// asset. It mirrors `crates/oxabl/src/self_update/unzip.rs`.
//
// The central directory is the truth (a writer that streams puts the sizes
// after the data). Only the methods "stored" and "deflate" are known.
// Encryption, zip64, several parts, a duplicate name and a CRC that differs are
// refused. The archive is checked against its SHA-256 before this runs; the
// checks here keep a damaged or odd archive from reading outside itself.
//
// Like `server.ts`, this module is free of any `vscode` import.

import * as zlib from "node:zlib";

const EOCD_SIGNATURE = 0x06054b50;
const EOCD_LEN = 22;
const CENTRAL_SIGNATURE = 0x02014b50;
const CENTRAL_LEN = 46;
const LOCAL_SIGNATURE = 0x04034b50;
const LOCAL_LEN = 30;
const MAX_COMMENT = 0xffff;
const STORED = 0;
const DEFLATED = 8;
const ENCRYPTED = 1;

export class ZipError extends Error {}

const DAMAGED = "the zip archive is damaged";

const CRC_TABLE = (() => {
  const table = new Uint32Array(256);
  for (let n = 0; n < 256; n++) {
    let c = n;
    for (let k = 0; k < 8; k++) {
      c = c & 1 ? 0xedb88320 ^ (c >>> 1) : c >>> 1;
    }
    table[n] = c >>> 0;
  }
  return table;
})();

/** The CRC-32 of `bytes`, as a zip stores it. */
export function crc32(bytes: Uint8Array): number {
  let c = 0xffffffff;
  for (const b of bytes) {
    c = CRC_TABLE[(c ^ b) & 0xff] ^ (c >>> 8);
  }
  return (c ^ 0xffffffff) >>> 0;
}

function u16(bytes: Buffer, at: number): number {
  if (at < 0 || at + 2 > bytes.length) {
    throw new ZipError(DAMAGED);
  }
  return bytes.readUInt16LE(at);
}

function u32(bytes: Buffer, at: number): number {
  if (at < 0 || at + 4 > bytes.length) {
    throw new ZipError(DAMAGED);
  }
  return bytes.readUInt32LE(at);
}

/** Where the end-of-central-directory record is: the last signature whose comment reaches exactly the end. */
function findEnd(archive: Buffer): number | undefined {
  const last = archive.length - EOCD_LEN;
  for (let at = last; at >= Math.max(0, last - MAX_COMMENT); at--) {
    if (archive.readUInt32LE(at) === EOCD_SIGNATURE && at + EOCD_LEN + archive.readUInt16LE(at + 20) === archive.length) {
      return at;
    }
  }
  return undefined;
}

interface Entry {
  flags: number;
  method: number;
  crc: number;
  compressed: number;
  size: number;
  local: number;
}

function findEntry(archive: Buffer, name: string): Entry {
  const end = findEnd(archive);
  if (end === undefined) {
    throw new ZipError("the download is not a zip archive");
  }
  const disk = u16(archive, end + 4);
  const directoryDisk = u16(archive, end + 6);
  const onDisk = u16(archive, end + 8);
  const count = u16(archive, end + 10);
  const offset = u32(archive, end + 16);
  if (disk !== 0 || directoryDisk !== 0 || onDisk !== count) {
    throw new ZipError("a zip archive in several parts is not supported");
  }
  if (count === 0xffff || offset === 0xffffffff) {
    throw new ZipError("a zip64 archive is not supported");
  }
  const wanted = Buffer.from(name, "utf8");
  let at = offset;
  let found: Entry | undefined;
  for (let i = 0; i < count; i++) {
    if (u32(archive, at) !== CENTRAL_SIGNATURE) {
      throw new ZipError(DAMAGED);
    }
    const nameLen = u16(archive, at + 28);
    const extraLen = u16(archive, at + 30);
    const commentLen = u16(archive, at + 32);
    const nameAt = at + CENTRAL_LEN;
    if (nameAt + nameLen > archive.length) {
      throw new ZipError(DAMAGED);
    }
    if (archive.subarray(nameAt, nameAt + nameLen).equals(wanted)) {
      if (found) {
        throw new ZipError(`the zip archive holds ${name} twice`);
      }
      found = {
        flags: u16(archive, at + 8),
        method: u16(archive, at + 10),
        crc: u32(archive, at + 16),
        compressed: u32(archive, at + 20),
        size: u32(archive, at + 24),
        local: u32(archive, at + 42),
      };
    }
    at = nameAt + nameLen + extraLen + commentLen;
  }
  if (!found) {
    throw new ZipError(`the zip archive holds no ${name}`);
  }
  return found;
}

/** The bytes of the file `name`, at most `limit` of them. Throws a `ZipError` for anything it does not fully understand. */
export function readZipEntry(archive: Buffer, name: string, limit: number): Buffer {
  const entry = findEntry(archive, name);
  if (entry.flags & ENCRYPTED) {
    throw new ZipError(`${name} in the zip archive is encrypted`);
  }
  if (entry.compressed === 0xffffffff || entry.size === 0xffffffff) {
    throw new ZipError("a zip64 archive is not supported");
  }
  if (entry.size > limit) {
    throw new ZipError(`${name} in the zip archive is too large`);
  }
  if (u32(archive, entry.local) !== LOCAL_SIGNATURE) {
    throw new ZipError(DAMAGED);
  }
  const start = entry.local + LOCAL_LEN + u16(archive, entry.local + 26) + u16(archive, entry.local + 28);
  const packed = archive.subarray(start, start + entry.compressed);
  if (packed.length !== entry.compressed) {
    throw new ZipError(DAMAGED);
  }
  let body: Buffer;
  if (entry.method === STORED) {
    if (entry.compressed !== entry.size) {
      throw new ZipError(DAMAGED);
    }
    body = Buffer.from(packed);
  } else if (entry.method === DEFLATED) {
    try {
      // One byte more than declared: a stream that holds more than it says is caught, not followed.
      body = zlib.inflateRawSync(packed, { maxOutputLength: entry.size + 1 });
    } catch (err) {
      throw new ZipError(`the zip archive does not inflate: ${err instanceof Error ? err.message : err}`);
    }
  } else {
    throw new ZipError(`${name} uses the zip method ${entry.method}, which is not supported`);
  }
  if (body.length !== entry.size || crc32(body) !== entry.crc) {
    throw new ZipError(`${name} in the zip archive does not match its checksum`);
  }
  return body;
}
