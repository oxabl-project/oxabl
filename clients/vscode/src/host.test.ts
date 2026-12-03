import { describe, expect, it } from "vitest";

import { classifyHost, hostMessage, isAlpine, parseTargetMarker, targetRuleFor, vsixTarget } from "./host";

describe("classifyHost", () => {
  it("supports Linux x86_64 locally and in every remote kind", () => {
    for (const remoteName of [undefined, "wsl", "ssh-remote", "dev-container"]) {
      expect(classifyHost({ platform: "linux", arch: "x64", remoteName })).toEqual({ kind: "supported" });
    }
  });

  it("supports Windows x86_64 locally and in every remote kind", () => {
    for (const remoteName of [undefined, "ssh-remote", "dev-container"]) {
      expect(classifyHost({ platform: "win32", arch: "x64", remoteName })).toEqual({ kind: "supported" });
    }
  });

  it("offers WSL only in a local Windows window of another architecture", () => {
    expect(classifyHost({ platform: "win32", arch: "arm64" })).toEqual({ kind: "windows", arch: "arm64" });
    expect(classifyHost({ platform: "win32", arch: "ia32" })).toEqual({ kind: "windows", arch: "ia32" });
  });

  it("does not offer WSL in a Windows remote window of another architecture", () => {
    expect(classifyHost({ platform: "win32", arch: "arm64", remoteName: "ssh-remote" }).kind).toBe("unsupported");
  });

  it("supports no other platform or architecture", () => {
    expect(classifyHost({ platform: "darwin", arch: "arm64" }).kind).toBe("unsupported");
    expect(classifyHost({ platform: "darwin", arch: "x64" }).kind).toBe("unsupported");
    expect(classifyHost({ platform: "linux", arch: "arm64" }).kind).toBe("unsupported");
  });
});

describe("hostMessage", () => {
  it("names both released platforms and points other hosts to cargo install", () => {
    const text = hostMessage({ kind: "unsupported", platform: "darwin", arch: "arm64" });
    expect(text).toContain("Linux x86_64 and Windows x86_64");
    expect(text).toContain("darwin arm64");
    expect(text).toContain("cargo install oxabl");
  });

  it("points an unsupported Windows architecture to WSL", () => {
    const text = hostMessage({ kind: "windows", arch: "arm64" });
    expect(text).toContain("Linux x86_64 and Windows x86_64");
    expect(text).toContain("win32 arm64");
    expect(text).toContain("WSL");
  });
});

describe("vsixTarget", () => {
  it("gives the target of each released platform", () => {
    expect(vsixTarget("linux", "x64")).toBe("linux-x64");
    expect(vsixTarget("win32", "x64")).toBe("win32-x64");
  });

  it("gives the Alpine target for a Linux host whose os-release says ID=alpine", () => {
    expect(vsixTarget("linux", "x64", "NAME=Alpine\nID=alpine\nVERSION_ID=3.20.0\n")).toBe("alpine-x64");
    expect(vsixTarget("linux", "x64", 'NAME="Alpine Linux"\nID="alpine"\n')).toBe("alpine-x64");
    expect(vsixTarget("linux", "x64", "ID=alpine\r\nVERSION_ID=3.20.0\r\n")).toBe("alpine-x64");
  });

  it("gives the Linux target for any other Linux host, also when ID_LIKE names alpine", () => {
    expect(vsixTarget("linux", "x64", "ID=ubuntu\nID_LIKE=debian\n")).toBe("linux-x64");
    expect(vsixTarget("linux", "x64", "ID=wolfi\nID_LIKE=alpine\nVARIANT_ID=alpine\n")).toBe("linux-x64");
    expect(vsixTarget("linux", "x64", "ID=alpine-edge\n")).toBe("linux-x64");
    expect(vsixTarget("linux", "x64", "PRETTY_NAME=alpine\n")).toBe("linux-x64");
  });

  it("gives the Linux target when os-release cannot be read", () => {
    expect(vsixTarget("linux", "x64", undefined)).toBe("linux-x64");
    expect(vsixTarget("linux", "x64")).toBe("linux-x64");
    expect(vsixTarget("linux", "x64", "")).toBe("linux-x64");
  });

  it("reads os-release for Linux only", () => {
    expect(vsixTarget("win32", "x64", "ID=alpine\n")).toBe("win32-x64");
    expect(vsixTarget("linux", "arm64", "ID=alpine\n")).toBeUndefined();
  });

  it("gives none for a host with no released binary", () => {
    expect(vsixTarget("win32", "arm64")).toBeUndefined();
    expect(vsixTarget("linux", "arm64")).toBeUndefined();
    expect(vsixTarget("darwin", "x64")).toBeUndefined();
  });
});

describe("isAlpine", () => {
  it("matches the ID line only", () => {
    expect(isAlpine("ID=alpine")).toBe(true);
    expect(isAlpine("ID_LIKE=alpine")).toBe(false);
    expect(isAlpine(undefined)).toBe(false);
  });
});

describe("parseTargetMarker", () => {
  it("reads one of the released targets, with or without the final line feed", () => {
    expect(parseTargetMarker("linux-x64\n")).toBe("linux-x64");
    expect(parseTargetMarker("alpine-x64")).toBe("alpine-x64");
    expect(parseTargetMarker("win32-x64\r\n")).toBe("win32-x64");
  });

  it("reads nothing from a text that names no released target", () => {
    for (const text of [undefined, "", "\n", "linux-arm64\n", "linux-x64 alpine-x64", "../linux-x64", "LINUX-X64"]) {
      expect(parseTargetMarker(text)).toBeUndefined();
    }
  });
});

describe("targetRuleFor", () => {
  it("requires the target of the marker for an install that carries a binary", () => {
    expect(targetRuleFor("linux-x64", true, "linux-x64\n")).toEqual({ require: "linux-x64" });
    expect(targetRuleFor("win32-x64", true, "win32-x64\n")).toEqual({ require: "win32-x64" });
  });

  it("keeps the binary on a host with no target of its own (linux arm64 under emulation)", () => {
    expect(targetRuleFor(undefined, true, "linux-x64\n")).toEqual({ require: "linux-x64" });
  });

  it("follows the marker, not the host, when the two differ", () => {
    expect(targetRuleFor("alpine-x64", true, "linux-x64\n")).toEqual({ require: "linux-x64" });
  });

  it("falls back to the host target when the marker is missing or names no target", () => {
    expect(targetRuleFor("linux-x64", true, undefined)).toEqual({ require: "linux-x64" });
    expect(targetRuleFor("alpine-x64", true, "garbage")).toEqual({ require: "alpine-x64" });
  });

  it("gives no rule for a binary with no marker on a host with no target", () => {
    expect(targetRuleFor(undefined, true, undefined)).toBeUndefined();
  });

  it("prefers the platform VSIX for a universal install, and ignores a marker there", () => {
    expect(targetRuleFor("linux-x64", false, undefined)).toEqual({ prefer: "linux-x64" });
    expect(targetRuleFor("linux-x64", false, "win32-x64\n")).toEqual({ prefer: "linux-x64" });
    expect(targetRuleFor(undefined, false, undefined)).toBeUndefined();
  });
});
