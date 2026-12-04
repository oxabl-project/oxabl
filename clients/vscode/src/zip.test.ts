import * as zlib from "node:zlib";
import { describe, expect, it } from "vitest";

import { ZipError, crc32, readZipEntry } from "./zip";

interface Member {
  name: string;
  body: Buffer;
  method?: number;
  /** Overrides for a damaged archive. */
  crc?: number;
  size?: number;
  flags?: number;
  /** The bytes to store when they differ from what `body` gives. */
  packed?: Buffer;
}

/** A zip writer for the tests: a local header, the data, a central directory, an end record. */
function zip(members: Member[], comment = ""): Buffer {
  const parts: Buffer[] = [];
  const central: Buffer[] = [];
  let offset = 0;
  for (const m of members) {
    const method = m.method ?? 8;
    const packed = m.packed ?? (method === 8 ? zlib.deflateRawSync(m.body) : m.body);
    const name = Buffer.from(m.name);
    const crc = m.crc ?? crc32(m.body);
    const size = m.size ?? m.body.length;
    const local = Buffer.alloc(30);
    local.writeUInt32LE(0x04034b50, 0);
    local.writeUInt16LE(20, 4);
    local.writeUInt16LE(m.flags ?? 0, 6);
    local.writeUInt16LE(method, 8);
    local.writeUInt32LE(crc, 14);
    local.writeUInt32LE(packed.length, 18);
    local.writeUInt32LE(size, 22);
    local.writeUInt16LE(name.length, 26);
    parts.push(local, name, packed);
    const entry = Buffer.alloc(46);
    entry.writeUInt32LE(0x02014b50, 0);
    entry.writeUInt16LE(20, 4);
    entry.writeUInt16LE(20, 6);
    entry.writeUInt16LE(m.flags ?? 0, 8);
    entry.writeUInt16LE(method, 10);
    entry.writeUInt32LE(crc, 16);
    entry.writeUInt32LE(packed.length, 20);
    entry.writeUInt32LE(size, 24);
    entry.writeUInt16LE(name.length, 28);
    entry.writeUInt32LE(offset, 42);
    central.push(entry, name);
    offset += local.length + name.length + packed.length;
  }
  const directory = Buffer.concat(central);
  const end = Buffer.alloc(22);
  end.writeUInt32LE(0x06054b50, 0);
  end.writeUInt16LE(members.length, 8);
  end.writeUInt16LE(members.length, 10);
  end.writeUInt32LE(directory.length, 12);
  end.writeUInt32LE(offset, 16);
  end.writeUInt16LE(comment.length, 20);
  return Buffer.concat([...parts, directory, end, Buffer.from(comment)]);
}

const BODY = Buffer.from("MZ pretend executable, repeated: abcabcabcabcabcabcabcabcabcabc");
const LIMIT = 1 << 20;

function refused(archive: Buffer, name = "oxabl.exe"): string {
  try {
    readZipEntry(archive, name, LIMIT);
  } catch (err) {
    expect(err).toBeInstanceOf(ZipError);
    return (err as Error).message;
  }
  throw new Error("the archive was accepted");
}

describe("crc32", () => {
  it("is the standard CRC-32", () => {
    expect(crc32(Buffer.from("123456789"))).toBe(0xcbf43926);
  });
});

describe("readZipEntry", () => {
  it("reads a stored and a deflated entry", () => {
    for (const method of [0, 8]) {
      const archive = zip([
        { name: "a.txt", body: Buffer.from("other"), method },
        { name: "oxabl.exe", body: BODY, method },
      ]);
      expect(readZipEntry(archive, "oxabl.exe", LIMIT)).toEqual(BODY);
      expect(readZipEntry(archive, "a.txt", LIMIT).toString()).toBe("other");
    }
  });

  it("reads an archive that has a comment", () => {
    expect(readZipEntry(zip([{ name: "oxabl.exe", body: BODY }], "a comment"), "oxabl.exe", LIMIT)).toEqual(BODY);
  });

  it("matches only the exact name", () => {
    for (const name of ["bin/oxabl.exe", "oxabl", "OXABL.EXE", "oxabl.exe/"]) {
      expect(refused(zip([{ name, body: BODY }]))).toContain("holds no oxabl.exe");
    }
  });

  it("refuses a name that occurs twice", () => {
    expect(
      refused(
        zip([
          { name: "oxabl.exe", body: BODY },
          { name: "oxabl.exe", body: Buffer.from("evil") },
        ]),
      ),
    ).toContain("twice");
  });

  it("refuses a CRC that differs", () => {
    expect(refused(zip([{ name: "oxabl.exe", body: BODY, crc: crc32(BODY) ^ 1 }]))).toContain("checksum");
  });

  it("refuses an entry that inflates to more than it declares", () => {
    expect(refused(zip([{ name: "oxabl.exe", body: BODY, size: BODY.length - 5 }]))).toContain("does not inflate");
  });

  it("refuses an entry that inflates to less than it declares", () => {
    expect(refused(zip([{ name: "oxabl.exe", body: BODY, size: BODY.length + 5 }]))).toContain("checksum");
  });

  it("refuses an entry over the limit", () => {
    expect(() => readZipEntry(zip([{ name: "oxabl.exe", body: BODY }]), "oxabl.exe", BODY.length - 1)).toThrow(
      /too large/,
    );
  });

  it("refuses an encrypted entry", () => {
    expect(refused(zip([{ name: "oxabl.exe", body: BODY, flags: 1 }]))).toContain("encrypted");
  });

  it("refuses a method it does not know", () => {
    expect(refused(zip([{ name: "oxabl.exe", body: BODY, method: 12, packed: BODY }]))).toContain("zip method 12");
  });

  it("refuses a stored entry whose sizes differ", () => {
    expect(refused(zip([{ name: "oxabl.exe", body: BODY, method: 0, size: BODY.length - 1 }]))).toContain("damaged");
  });

  it("refuses text that is not a zip archive, and a truncated one", () => {
    expect(refused(Buffer.from("not a zip archive at all, just text"))).toContain("not a zip archive");
    expect(refused(Buffer.alloc(0))).toContain("not a zip archive");
    const archive = zip([{ name: "oxabl.exe", body: BODY }]);
    expect(refused(archive.subarray(0, archive.length - 10))).toMatch(/not a zip archive|damaged/);
  });

  it("refuses a central directory that points outside the archive", () => {
    const archive = zip([{ name: "oxabl.exe", body: BODY }]);
    archive.writeUInt32LE(archive.length + 100, archive.length - 22 + 16);
    expect(refused(archive)).toContain("damaged");
  });

  it("refuses a local header offset that points outside the archive", () => {
    const archive = zip([{ name: "oxabl.exe", body: BODY }]);
    const central = archive.indexOf(Buffer.from([0x50, 0x4b, 0x01, 0x02]));
    archive.writeUInt32LE(archive.length * 2, central + 42);
    expect(refused(archive)).toContain("damaged");
  });
});
