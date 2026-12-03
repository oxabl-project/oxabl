// Helpers for tests that spell a path as POSIX text. The code under test reads and builds the paths of the
// host (`path.join`, `path.resolve`), so on Windows `/w/p` is `C:\w\p` (the drive of the working directory).

import * as path from "node:path";

/** The path of the host for a POSIX spelling: `/w/p/a.p` is `C:\w\p\a.p` on Windows, and itself elsewhere. */
export const native = (posixPath: string): string => path.resolve(posixPath);

/** `native` of each of the paths. */
export const natives = (posixPaths: readonly string[]): string[] => posixPaths.map(native);
