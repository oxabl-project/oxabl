import { describe, expect, it } from "vitest";

import { newerBuildMessage, Refusal, ReloadNotice } from "./newerBuild";

const refusal = { code: -32803, message: "oxabl: a newer oxabl takes over: reload the window", data: { oxablReason: "newerBuild" } };

describe("newerBuildMessage", () => {
  it("reads only the refusal for a newer build", () => {
    expect(newerBuildMessage(refusal)).toBe(refusal.message);
    expect(newerBuildMessage({ ...refusal, data: { oxablReason: "other" } })).toBeUndefined();
    expect(newerBuildMessage({ ...refusal, data: undefined })).toBeUndefined();
    expect(newerBuildMessage(new Error("Pending response rejected since connection got disposed"))).toBeUndefined();
    expect(newerBuildMessage(undefined)).toBeUndefined();
    expect(newerBuildMessage("newerBuild")).toBeUndefined();
  });
});

describe("a window with refused clients", () => {
  it("shows the message once, and again only after a restart the person asked for", () => {
    const shown: string[] = [];
    const notice = new ReloadNotice((message) => shown.push(message));
    const first = new Refusal(notice);
    const second = new Refusal(notice);

    expect(first.refused).toBe(false);
    expect(first.take(refusal)).toBe(true);
    expect(first.take(refusal)).toBe(true);
    expect(second.take(refusal)).toBe(true);
    expect([first.refused, second.refused]).toEqual([true, true]);
    expect(shown).toEqual([refusal.message]);

    notice.reset();
    expect(new Refusal(notice).take(refusal)).toBe(true);
    expect(shown).toEqual([refusal.message, refusal.message]);
  });

  it("leaves every other failure to the library", () => {
    const shown: string[] = [];
    const other = new Refusal(new ReloadNotice((message) => shown.push(message)));
    expect(other.take(new Error("spawn oxabl ENOENT"))).toBe(false);
    expect(other.refused).toBe(false);
    expect(shown).toEqual([]);
  });
});
