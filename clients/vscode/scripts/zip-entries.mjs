// Lists a zip archive (a VSIX) or prints one of its files, with Node alone, so
// `package-vsix.sh` and the e2e runner need no `unzip` (Windows has none).
//
//   node scripts/zip-entries.mjs <file.vsix>               one entry name per line
//   node scripts/zip-entries.mjs <file.vsix> --cat <name>  the bytes of one entry
//
// It reads the central directory and knows the methods "stored" and "deflate",
// which is all `vsce` writes. Anything else is an error, never a guess.

import fs from "node:fs";
import { pathToFileURL } from "node:url";
import zlib from "node:zlib";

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
function crc32(bytes) {
  if (typeof zlib.crc32 === "function") return zlib.crc32(bytes) >>> 0;
  let c = 0xffffffff;
  for (const b of bytes) {
    c = CRC_TABLE[(c ^ b) & 0xff] ^ (c >>> 8);
  }
  return (c ^ 0xffffffff) >>> 0;
}

/** The entries of `archive` as `{ name, method, crc32, compressed, uncompressed, local }`. */
export function zipEntries(archive) {
  let end = -1;
  for (let at = archive.length - 22; at >= Math.max(0, archive.length - 22 - 0xffff); at--) {
    if (archive.readUInt32LE(at) === 0x06054b50 && at + 22 + archive.readUInt16LE(at + 20) === archive.length) {
      end = at;
      break;
    }
  }
  if (end < 0) throw new Error("not a zip archive");
  const count = archive.readUInt16LE(end + 10);
  let at = archive.readUInt32LE(end + 16);
  const entries = [];
  for (let i = 0; i < count; i++) {
    if (archive.readUInt32LE(at) !== 0x02014b50) throw new Error("the zip archive is damaged");
    const nameLen = archive.readUInt16LE(at + 28);
    entries.push({
      name: archive.toString("utf8", at + 46, at + 46 + nameLen),
      method: archive.readUInt16LE(at + 10),
      crc32: archive.readUInt32LE(at + 16),
      compressed: archive.readUInt32LE(at + 20),
      uncompressed: archive.readUInt32LE(at + 24),
      local: archive.readUInt32LE(at + 42),
    });
    at += 46 + nameLen + archive.readUInt16LE(at + 30) + archive.readUInt16LE(at + 32);
  }
  return entries;
}

/** The bytes of the entry `name`. */
export function readEntry(archive, name) {
  const entry = zipEntries(archive).find((e) => e.name === name);
  if (!entry) throw new Error(`the zip archive holds no ${name}`);
  const dataOffset =
    entry.local + 30 + archive.readUInt16LE(entry.local + 26) + archive.readUInt16LE(entry.local + 28);
  if (dataOffset + entry.compressed > archive.length) {
    throw new Error(`the zip archive is truncated: ${name} runs past the end`);
  }
  const packed = archive.subarray(dataOffset, dataOffset + entry.compressed);
  let out;
  if (entry.method === 0) {
    out = packed;
  } else if (entry.method === 8) {
    out = zlib.inflateRawSync(packed, { maxOutputLength: entry.uncompressed });
  } else {
    throw new Error(`${name} uses the zip method ${entry.method}`);
  }
  if (out.length !== entry.uncompressed) {
    throw new Error(
      `${name} is ${out.length} bytes, but the zip directory says ${entry.uncompressed}`,
    );
  }
  if (crc32(out) !== entry.crc32) {
    throw new Error(`${name} does not match its CRC-32`);
  }
  return out;
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  const [file, flag, name] = process.argv.slice(2);
  if (!file || (flag && (flag !== "--cat" || !name))) {
    console.error("usage: zip-entries.mjs <file> [--cat <name>]");
    process.exit(2);
  }
  try {
    const archive = fs.readFileSync(file);
    if (flag) process.stdout.write(readEntry(archive, name));
    else process.stdout.write(zipEntries(archive).map((e) => `${e.name}\n`).join(""));
  } catch (err) {
    console.error(`zip-entries: ${err.message}`);
    process.exit(1);
  }
}
