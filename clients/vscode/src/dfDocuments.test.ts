import { describe, expect, it } from "vitest";

import { DfDocuments, isDfUri, serverTakesDfDocuments } from "./dfDocuments";

const doc = (uri: string, languageId: string) => ({ languageId, uri: { toString: () => uri } });
const df = doc("file:///w/project/schema/app.df", "df");
const abl = doc("file:///w/project/src/main.p", "abl");
const request = (uri: string) => ({ textDocument: { uri }, position: { line: 0, character: 0 } });

describe("serverTakesDfDocuments", () => {
  it("is true only when the server says so in the experimental capabilities", () => {
    expect(serverTakesDfDocuments({ experimental: { dfDocuments: true } })).toBe(true);
    expect(serverTakesDfDocuments({ experimental: { readOnlyDocuments: true, dfDocuments: true } })).toBe(true);
    expect(serverTakesDfDocuments({ experimental: { dfDocuments: false } })).toBe(false);
    expect(serverTakesDfDocuments({ experimental: { dfDocuments: "yes" } })).toBe(false);
    expect(serverTakesDfDocuments({ experimental: { readOnlyDocuments: true } })).toBe(false);
    expect(serverTakesDfDocuments({ experimental: {} })).toBe(false);
    expect(serverTakesDfDocuments({ experimental: true })).toBe(false);
    expect(serverTakesDfDocuments({ experimental: null })).toBe(false);
    expect(serverTakesDfDocuments({})).toBe(false);
    expect(serverTakesDfDocuments(undefined)).toBe(false);
  });
});

describe("isDfUri", () => {
  it("reads the path, in any case", () => {
    expect(isDfUri("file:///w/a.df")).toBe(true);
    expect(isDfUri("file:///w/A.DF")).toBe(true);
    expect(isDfUri("file:///w/a.Df?x=1")).toBe(true);
    expect(isDfUri("file:///w/a.df#frag")).toBe(true);
    expect(isDfUri("file:///w/a.p")).toBe(false);
    expect(isDfUri("file:///w/a.df.bak")).toBe(false);
    expect(isDfUri("file:///w/a.p?name=b.df")).toBe(false);
    expect(isDfUri("file:///w/df")).toBe(false);
  });
});

describe("DfDocuments with a server that takes .df documents", () => {
  const gate = () => new DfDocuments(() => true);

  it("sends every event and request of a .df document", () => {
    const g = gate();
    expect(g.open(df)).toBe(true);
    expect(g.sends(df)).toBe(true);
    expect(g.takes(request(df.uri.toString()))).toBe(true);
    expect(g.close(df)).toBe(true);
  });
});

describe("DfDocuments with a server that does not take .df documents", () => {
  const gate = () => new DfDocuments(() => false);

  it("sends no event of a .df document", () => {
    const g = gate();
    expect(g.open(df)).toBe(false);
    expect(g.sends(df)).toBe(false);
    expect(g.close(df)).toBe(false);
  });

  it("gives no answer to a request about a .df document", () => {
    const g = gate();
    g.open(df);
    expect(g.takes(request(df.uri.toString()))).toBe(false);
    // A path that ends in .df is enough, also for a document the gate did not see open.
    expect(g.takes(request("file:///w/other/Upper.DF"))).toBe(false);
  });

  it("keeps a document of the df language whose path has another ending away from the server", () => {
    const g = gate();
    const renamed = doc("file:///w/project/schema/app.schema", "df");
    expect(g.open(renamed)).toBe(false);
    expect(g.takes(request(renamed.uri.toString()))).toBe(false);
    // After its close the gate has forgotten it.
    g.close(renamed);
    expect(g.takes(request(renamed.uri.toString()))).toBe(true);
  });

  it("leaves an ABL document alone", () => {
    const g = gate();
    expect(g.open(abl)).toBe(true);
    expect(g.sends(abl)).toBe(true);
    expect(g.close(abl)).toBe(true);
    expect(g.takes(request(abl.uri.toString()))).toBe(true);
  });

  it("lets a request that names no document go", () => {
    const g = gate();
    expect(g.takes({ query: "x" })).toBe(true);
    expect(g.takes(undefined)).toBe(true);
    expect(g.takes({ textDocument: {} })).toBe(true);
  });

  it("forgets every document on reset", () => {
    const g = gate();
    const renamed = doc("file:///w/project/schema/app.schema", "df");
    g.open(renamed);
    g.reset();
    expect(g.takes(request(renamed.uri.toString()))).toBe(true);
  });
});

describe("DfDocuments when the server changes its mind", () => {
  it("asks the server's answer at each call, so a restart with a new server applies", () => {
    let takes = false;
    const g = new DfDocuments(() => takes);
    expect(g.open(df)).toBe(false);
    takes = true;
    expect(g.sends(df)).toBe(true);
    expect(g.takes(request(df.uri.toString()))).toBe(true);
  });
});

describe("DfDocuments wired to the capabilities of the server, as the client does", () => {
  const wired = (capabilities: { experimental?: unknown } | undefined) =>
    new DfDocuments(() => serverTakesDfDocuments(capabilities));

  it("gives a server with experimental.dfDocuments the events and the requests", () => {
    const g = wired({ experimental: { readOnlyDocuments: true, dfDocuments: true } });
    expect(g.open(df)).toBe(true);
    expect(g.sends(df)).toBe(true);
    expect(g.takes(request(df.uri.toString()))).toBe(true);
    expect(g.close(df)).toBe(true);
  });

  it("gives an old server no event, and a request gets no answer", () => {
    for (const capabilities of [undefined, {}, { experimental: { readOnlyDocuments: true } }]) {
      const g = wired(capabilities);
      expect(g.open(df)).toBe(false);
      expect(g.sends(df)).toBe(false);
      expect(g.takes(request(df.uri.toString()))).toBe(false);
      expect(g.close(df)).toBe(false);
      // An ABL document is as it was.
      expect(g.open(abl)).toBe(true);
      expect(g.takes(request(abl.uri.toString()))).toBe(true);
    }
  });
});
