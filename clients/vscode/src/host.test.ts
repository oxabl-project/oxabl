import { describe, expect, it } from "vitest";

import { classifyHost, hostMessage, vsixTarget } from "./host";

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

  it("gives none for a host with no released binary", () => {
    expect(vsixTarget("win32", "arm64")).toBeUndefined();
    expect(vsixTarget("linux", "arm64")).toBeUndefined();
    expect(vsixTarget("darwin", "x64")).toBeUndefined();
  });
});
