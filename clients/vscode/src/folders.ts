// Which workspace folder serves a file, when a window has several folders.
//
// Like `roots.ts`, this module is free of any `vscode` import.

import { isAbsolute } from "node:path";

import { isInside } from "./roots";

/** `single`: one client for the window. `multi`: one client for each owning folder. */
export type Mode = "single" | "multi";

/** A window with two or more folders gets a client for each folder. */
export function modeOf(folderCount: number): Mode {
  return folderCount >= 2 ? "multi" : "single";
}

/**
 * The folders that own files. A folder inside another folder of the window
 * owns nothing: the outermost folder owns its files. Of two folders with the
 * same path, the first owns.
 */
export function owningFolders<T extends { fsPath: string }>(folders: readonly T[]): T[] {
  return folders.filter(
    (folder, at) =>
      !folders.some(
        (other, otherAt) =>
          otherAt !== at &&
          isInside(folder.fsPath, other.fsPath) &&
          (!isInside(other.fsPath, folder.fsPath) || otherAt < at),
      ),
  );
}

/** The folder of `owning` (see {@link owningFolders}) that holds `file`, if any. */
export function ownerOf<T extends { fsPath: string }>(file: string, owning: readonly T[]): T | undefined {
  return owning.find((folder) => isInside(file, folder.fsPath));
}

/**
 * The folder that a language model tool of a window with several folders asks:
 * the one it names, else the one that holds its absolute `file`. A relative path
 * or none cannot choose, so the reason says what to give.
 */
export function toolFolder<T extends { name: string; fsPath: string }>(
  owning: readonly T[],
  name: string | undefined,
  file: string | undefined,
): { folder: T } | { error: string } {
  const names = owning.map((folder) => folder.name).join(", ");
  if (name !== undefined) {
    const named = owning.find((folder) => folder.name === name);
    return named ? { folder: named } : { error: `no workspace folder is named \`${name}\` (folders: ${names})` };
  }
  const holder = file !== undefined && isAbsolute(file) ? ownerOf(file, owning) : undefined;
  if (holder) {
    return { folder: holder };
  }
  return {
    error:
      file !== undefined && isAbsolute(file)
        ? `${file} is outside every workspace folder (folders: ${names})`
        : `the window has several workspace folders (${names}): give an absolute \`path\` or the \`folder\``,
  };
}
