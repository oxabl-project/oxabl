/// ASCII-lowercased names of every ABL system handle / pseudo-variable
/// seeded into the root scope. Includes the documented abbreviation forms
/// the lexer recognizes as distinct spellings (`TERM`, `ERROR-STAT`,
/// `RCODE-INFO`, ...) because the parser preserves source text and the
/// resolver only case-folds — it does not canonicalize abbreviations.
pub static SYSTEM_HANDLES: &[&str] = &[
    // Original v1 five
    "this-object",
    "super",
    "self",
    "session",
    "error-status",
    // ERROR-STATUS documented abbreviations (min ERROR-STAT)
    "error-stat",
    "error-statu",
    // Procedure handles
    "this-procedure",
    "source-procedure",
    "target-procedure",
    // Window / UI handles
    "current-window",
    "active-window",
    "default-window",
    "active-form",
    "mouse",
    "text-cursor",
    "focus",
    "clipboard",
    // FILE-INFO system handle
    "file-info",
    "file-information",
    // Event / logging / terminal
    "last-event",
    "last-even", // documented minimum abbreviation
    "log-manager",
    "dslog-manager",
    "terminal",
    "term", // documented minimum abbreviation
    "termi",
    "termin",
    "termina",
    // Web / COM
    "web-context",
    "web-con", // shortest spelling that 12.8.9 takes
    "web-cont",
    "web-conte",
    "web-contex",
    "com-self",
    // Tooling handles
    "debugger",
    "profiler",
    "compiler",
    "codebase-locator",
    // Color / font tables
    "color-table",
    "font-table",
    // RCODE-INFO system handle (min RCODE-INFO, full RCODE-INFORMATION)
    "rcode-info",
    "rcode-infor",
    "rcode-inform",
    "rcode-informa",
    "rcode-informat",
    "rcode-informati",
    "rcode-informatio",
    "rcode-information",
    // Object chain pseudo-handles
    "first-object",
    "last-object",
    // Security / audit
    "audit-control",
    "audit-policy",
    "security-policy",
    // Codepage table (corpus evidence, #58)
    "codepage-table",
];
