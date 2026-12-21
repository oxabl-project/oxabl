import { type ServerEntry, isServerEntry } from "./docsOpen";

/** A method of a built-in class that the method overrides or implements. It has no file: its page is the documentation. */
export interface BuiltinMethod {
  /** The declaring type. */
  class: string;
  kind: "class" | "interface" | "enum";
  member: string;
  /** The member line, as hover shows it. */
  signature: string;
  /** What `oxabl/docEntry` gives for the member. */
  docEntry: ServerEntry;
}

/** The answer of `oxabl/superMethod`: the locations, the built-in methods, and why the list can be short. */
export interface SuperMethodAnswer {
  locations: { uri: string; range: unknown }[];
  /** Present for a request that sends `builtins: true`. A server that predates the field gives each match as a gap. */
  builtins?: BuiltinMethod[];
  gaps: string[];
  /** Set when the cursor is on no method that the server reads: the list says nothing about overrides. */
  notAMethod?: string;
}

/** What the command does with an answer. */
export interface SuperMethodPlan {
  /**
   * `open` goes to the one method, `peek` lists several, `docs` opens the documentation view at the one built-in
   * method, `none` shows only the message.
   */
  action: "open" | "peek" | "docs" | "none";
  /** A message to show with the action, and how loudly. `offer` lists the built-in methods that "Open documentation" opens. */
  message?: { level: "info" | "warning"; text: string; offer?: BuiltinMethod[] };
}

const line = (method: BuiltinMethod): string => `${method.signature} of the built-in ${method.kind} ${method.class}`;

/**
 * The reasons an answer can be short are never dropped: an empty answer that
 * has one says that oxabl does not know, not that nothing is overridden. A
 * built-in method has no file, so it is never counted as a place to go to
 * when the answer has a location: the message names it, and offers the page.
 */
export function planSuperMethod(answer: SuperMethodAnswer): SuperMethodPlan {
  if (answer.notAMethod !== undefined) {
    return { action: "none", message: { level: "info", text: `${answer.notAMethod}.` } };
  }
  const count = answer.locations.length;
  const builtins = answer.builtins ?? [];
  const level = answer.gaps.length > 0 ? "warning" : "info";
  const gaps = answer.gaps.length > 0 ? ` The list can be short: ${answer.gaps.join("; ")}.` : "";
  if (count === 0 && builtins.length === 0) {
    return {
      action: "none",
      message:
        answer.gaps.length > 0
          ? { level: "warning", text: `oxabl: no super method found.${gaps}` }
          : { level: "info", text: "oxabl: this method does not override or implement another." },
    };
  }
  if (count === 0 && builtins.length === 1) {
    return { action: "docs", message: { level, text: `oxabl: overrides or implements ${line(builtins[0])}.${gaps}` } };
  }
  if (count === 0) {
    return {
      action: "none",
      message: { level, text: `oxabl: overrides or implements ${builtins.map(line).join("; ")}.${gaps}`, offer: builtins },
    };
  }
  const action = count === 1 ? "open" : "peek";
  if (builtins.length > 0) {
    return {
      action,
      message: { level, text: `oxabl: also overrides or implements ${builtins.map(line).join("; ")}.${gaps}`, offer: builtins },
    };
  }
  return answer.gaps.length > 0
    ? { action, message: { level: "warning", text: `oxabl: the super method${count === 1 ? "" : "s"} found.${gaps}` } }
    : { action };
}

function isBuiltinMethod(value: unknown): value is BuiltinMethod {
  if (typeof value !== "object" || value === null) {
    return false;
  }
  const method = value as Partial<BuiltinMethod>;
  return (
    typeof method.class === "string" &&
    (method.kind === "class" || method.kind === "interface" || method.kind === "enum") &&
    typeof method.member === "string" &&
    typeof method.signature === "string" &&
    isServerEntry(method.docEntry)
  );
}

/** Whether a value is an answer of `oxabl/superMethod`. A server without the request answers an error instead. */
export function isSuperMethodAnswer(value: unknown): value is SuperMethodAnswer {
  if (typeof value !== "object" || value === null) {
    return false;
  }
  const answer = value as Partial<SuperMethodAnswer>;
  return (
    Array.isArray(answer.locations) &&
    Array.isArray(answer.gaps) &&
    answer.gaps.every((gap) => typeof gap === "string") &&
    (answer.builtins === undefined || (Array.isArray(answer.builtins) && answer.builtins.every(isBuiltinMethod))) &&
    (answer.notAMethod === undefined || typeof answer.notAMethod === "string")
  );
}
