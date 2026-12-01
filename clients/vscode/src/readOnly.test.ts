import * as path from "node:path";
import { describe, expect, it } from "vitest";

import { READ_ONLY_SCHEMES, ReadOnlySync, serverTakesReadOnlyDocuments, viewedFile } from "./readOnly";

const root = path.join(path.sep, "w", "project");
const file = path.join(root, "src", "main.p");

describe("viewedFile", () => {
  it("gives the path of a git document inside a workspace folder", () => {
    expect(viewedFile({ scheme: "git", fsPath: file }, [root])).toBe(file);
  });

  it("serves the schemes of a diff view and no other", () => {
    expect(READ_ONLY_SCHEMES).toEqual(["git", "gitlens"]);
    expect(viewedFile({ scheme: "gitlens", fsPath: file }, [root])).toBe(file);
    for (const scheme of ["untitled", "output", "vscode-userdata", "https", "pr"]) {
      expect(viewedFile({ scheme, fsPath: file }, [root])).toBeUndefined();
    }
  });

  it("leaves a document outside every folder to the grammar", () => {
    expect(viewedFile({ scheme: "git", fsPath: path.join(path.sep, "w", "other", "main.p") }, [root])).toBeUndefined();
    expect(viewedFile({ scheme: "git", fsPath: path.join(path.sep, "w", "project2", "main.p") }, [root])).toBeUndefined();
    expect(viewedFile({ scheme: "git", fsPath: file }, [])).toBeUndefined();
  });

  it("takes the folder that holds the file, whichever it is", () => {
    const other = path.join(path.sep, "w", "other");
    expect(viewedFile({ scheme: "git", fsPath: file }, [other, root])).toBe(file);
  });

  it("refuses a path that is not absolute", () => {
    expect(viewedFile({ scheme: "git", fsPath: path.join("src", "main.p") }, [root])).toBeUndefined();
  });
});

describe("serverTakesReadOnlyDocuments", () => {
  it("is true only when the server says so in the experimental capabilities", () => {
    expect(serverTakesReadOnlyDocuments({ experimental: { readOnlyDocuments: true } })).toBe(true);
    expect(serverTakesReadOnlyDocuments({ experimental: { readOnlyDocuments: false } })).toBe(false);
    expect(serverTakesReadOnlyDocuments({ experimental: { readOnlyDocuments: "yes" } })).toBe(false);
    expect(serverTakesReadOnlyDocuments({ experimental: {} })).toBe(false);
    expect(serverTakesReadOnlyDocuments({ experimental: true })).toBe(false);
    expect(serverTakesReadOnlyDocuments({ experimental: null })).toBe(false);
    expect(serverTakesReadOnlyDocuments({})).toBe(false);
    expect(serverTakesReadOnlyDocuments(undefined)).toBe(false);
  });
});

describe("ReadOnlySync", () => {
  const git = { scheme: "git", fsPath: file, toString: () => `git:${file}?old` };
  const untitled = { scheme: "untitled", fsPath: "Untitled-1", toString: () => "untitled:Untitled-1" };
  const plain = { scheme: "file", fsPath: file, toString: () => `file://${file}` };

  it("announces a document when the server takes the announcement", () => {
    const sync = new ReadOnlySync(() => [root], () => true);
    expect(sync.open(git)).toBe(file);
    expect(sync.sent(git)).toBe(true);
    expect(sync.close(git)).toBe(true);
    expect(sync.sent(git)).toBe(false);
  });

  it("sends no document to a server that does not know the announcement", () => {
    // An older server takes a `git:` document for a buffer and analyses it as one.
    const sync = new ReadOnlySync(() => [root], () => false);
    expect(sync.open(git)).toBeUndefined();
    expect(sync.sent(git)).toBe(false);
    expect(sync.close(git)).toBe(false);
  });

  it("drops the change and the close of a document that was never announced", () => {
    const sync = new ReadOnlySync(() => [root], () => true);
    expect(sync.open(untitled)).toBeUndefined();
    expect(sync.sent(untitled)).toBe(false);
    expect(sync.close(untitled)).toBe(false);
    const outside = { scheme: "git", fsPath: path.join(path.sep, "w", "other", "a.p"), toString: () => "git:/w/other/a.p" };
    expect(sync.open(outside)).toBeUndefined();
    expect(sync.close(outside)).toBe(false);
  });

  it("lets a file document through whatever the server says", () => {
    const sync = new ReadOnlySync(() => [root], () => false);
    expect(sync.sent(plain)).toBe(true);
    expect(sync.close(plain)).toBe(true);
  });

  it("asks the server and the roots at each document", () => {
    let takes = false;
    const sync = new ReadOnlySync(() => [root], () => takes);
    expect(sync.open(git)).toBeUndefined();
    takes = true;
    expect(sync.open(git)).toBe(file);
  });

  it("answers no request about a document that the server does not have", () => {
    const ask = (sync: ReadOnlySync, uri: string) => sync.takes({ textDocument: { uri }, position: { line: 0, character: 0 } });
    const taking = new ReadOnlySync(() => [root], () => true);
    const old = new ReadOnlySync(() => [root], () => false);
    taking.open(git);
    old.open(git);
    expect(ask(taking, git.toString())).toBe(true);
    // An old server was never told about the document: any request about it fails there.
    expect(ask(old, git.toString())).toBe(false);
    expect(ask(taking, "git:/w/other/a.p?old")).toBe(false);
    expect(ask(taking, "untitled:Untitled-1")).toBe(false);
  });

  it("lets through the requests about a file and the requests that name no document", () => {
    const sync = new ReadOnlySync(() => [root], () => false);
    expect(sync.takes({ textDocument: { uri: `file://${file}` } })).toBe(true);
    expect(sync.takes({ query: "x" })).toBe(true);
    expect(sync.takes(undefined)).toBe(true);
    expect(sync.takes({ textDocument: {} })).toBe(true);
    expect(sync.takes({ textDocument: { uri: 5 } })).toBe(true);
  });

  it("forgets every announcement when the client stops", () => {
    const sync = new ReadOnlySync(() => [root], () => true);
    sync.open(git);
    sync.reset();
    expect(sync.sent(git)).toBe(false);
    expect(sync.takes({ textDocument: { uri: git.toString() } })).toBe(false);
    expect(sync.close(git)).toBe(false);
  });
});
