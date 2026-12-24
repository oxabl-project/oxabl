#[allow(unused_imports)]
use scraper::{Html, Selector};
use serde::Deserialize;
use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::Path;

mod builtin_catalog;
mod builtin_reflect;
mod df_grammar;
mod grammar;
mod handle_table;
mod progress_docs;
mod progress_handles;

// Target file paths relative to workspace root
const KIND_RS_PATH: &str = "crates/oxabl_lexer/src/kind.rs";
const BUILD_RS_PATH: &str = "crates/oxabl_lexer/build.rs";
const CALLABLE_RS_PATH: &str = "crates/oxabl_lexer/src/callable.rs";
const BUILTINS_RS_PATH: &str = "crates/oxabl_lexer/src/builtins.rs";
const RESERVED_RS_PATH: &str = "crates/oxabl_lexer/src/reserved.rs";
const FORMATTER_SPELLING_PATH: &str = "crates/oxabl_formatter/src/keyword_spelling.rs";
const GRAMMAR_PATH: &str = "clients/vscode/syntaxes/abl.tmLanguage.json";
const DF_GRAMMAR_PATH: &str = "clients/vscode/syntaxes/df.tmLanguage.json";
const DF_GRAMMAR_SOURCE: &str = "crates/oxabl_schema/src/grammar.rs";
const KEYWORD_DOCS_PATH: &str = "crates/oxabl_pipeline/src/keyword_docs.rs";
const SNIPPETS_JSON_PATH: &str = "clients/vscode/snippets/abl.json";
const SNIPPETS_RS_PATH: &str = "crates/oxabl_pipeline/src/completion/snippets.rs";

/// Unreserved built-in functions with a documented minimum abbreviation from
/// the Progress keyword index, as `(full name, minimum abbreviation)`.
pub(crate) const UNRESERVED_FUNCTION_ABBREVS: &[(&str, &str)] = &[
    ("absolute", "abs"),
    ("maximum", "max"),
    ("minimum", "min"),
    ("substring", "substr"),
    ("os-drives", "os-drive"),
    ("return-value", "return-val"),
    ("substitute", "subst"),
    ("truncate", "trunc"),
    ("widget-handle", "widget-h"),
    ("userid", "user"),
];

/// Functions that real code calls but the function index does not list: the
/// settable MEMPTR and codepage forms (`SET-SIZE(m) = 16`) and the case
/// conversions. OS-DIR is the `INPUT FROM OS-DIR(path)` source; the byte-order
/// names are the constants `SET-BYTE-ORDER(m) = BIG-ENDIAN` takes. LAST-KEY is
/// the hyphenated spelling of the LASTKEY function.
pub(crate) const UNINDEXED_FUNCTIONS: &[&str] = &[
    "big-endian",
    "fix-codepage",
    "host-byte-order",
    "last-key",
    "little-endian",
    "lower",
    "os-dir",
    "overlay",
    "put-bits",
    "put-byte",
    "put-bytes",
    "put-double",
    "put-float",
    "put-int64",
    "put-long",
    "put-short",
    "put-string",
    "put-unsigned-long",
    "put-unsigned-short",
    "set-byte-order",
    "set-pointer-value",
    "set-size",
    "upper",
];

/// Functions that are reserved phrases or statements in the index but are
/// called like functions: `VALUE(expr)` and `DYNAMIC-NEW`.
pub(crate) const PHRASE_FUNCTIONS: &[&str] = &["value", "dynamic-new"];

// =============================================================================
// TOML Override Structures
// =============================================================================

#[derive(Debug, Clone, Deserialize)]
pub struct OverrideFile {
    #[serde(default)]
    pub add: Vec<AddKeyword>,
    #[serde(default)]
    pub r#override: Vec<OverrideKeyword>,
    #[serde(default)]
    pub remove: Vec<RemoveKeyword>,
}

#[derive(Debug, Clone, Deserialize)]
pub struct AddKeyword {
    pub name: String,
    #[serde(default)]
    pub reserved: bool,
    pub keyword_type: Option<String>,
    pub min_abbreviation: Option<String>,
    pub doc_url: Option<String>,
}

#[derive(Debug, Clone, Deserialize)]
pub struct OverrideKeyword {
    pub name: String,
    pub reserved: Option<bool>,
    pub keyword_type: Option<String>,
    pub min_abbreviation: Option<String>,
    pub doc_url: Option<String>,
}

#[derive(Debug, Clone, Deserialize)]
pub struct RemoveKeyword {
    pub name: String,
}

/// Keyword info extracted from HTML
#[derive(Debug, Clone)]
pub struct HtmlKeyword {
    pub name: String,
    pub reserved: bool,
    pub min_abbreviation: Option<String>,
}

/// Entry from the JSON documentation index
#[derive(Debug, Clone, Deserialize)]
pub struct JsonEntry {
    pub bundle_id: String,
    #[serde(rename = "childEntries")]
    pub child_entries: Vec<JsonEntry>,
    pub id: Option<String>,
    pub nav_path: String,
    pub outputclasses: Vec<String>,
    pub title: String,
    pub url: String,
}

/// Keyword type extracted from JSON title
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum KeywordType {
    Function,
    Statement,
    Method,
    Property,
    Attribute,
    Event,
    Option,
    Phrase,
    Widget,
    Type,
    Operator,
    Handle,
    System,
    Preprocessor,
    Other(String),
}

impl KeywordType {
    fn from_title(title: &str) -> Option<(String, Self)> {
        let title = title.trim();

        // Order matters! More specific suffixes must come before less specific ones
        // e.g., " system handle" before " handle", " preprocessor directive" before " preprocessor"
        let suffixes = [
            (" function", KeywordType::Function),
            (" statement", KeywordType::Statement),
            (" method", KeywordType::Method),
            (" property", KeywordType::Property),
            (" attribute", KeywordType::Attribute),
            (" event", KeywordType::Event),
            (" option", KeywordType::Option),
            (" phrase", KeywordType::Phrase),
            (" widget", KeywordType::Widget),
            (" type", KeywordType::Type),
            (" operator", KeywordType::Operator),
            (" system handle", KeywordType::Handle), // Before " handle"
            (" handle", KeywordType::Handle),
            (" preprocessor directive", KeywordType::Preprocessor), // Before " preprocessor"
            (" preprocessor", KeywordType::Preprocessor),
        ];

        for (suffix, kw_type) in suffixes {
            if let Some(name) = title.strip_suffix(suffix) {
                return Some((name.to_uppercase(), kw_type));
            }
        }

        None
    }

    fn from_str(s: &str) -> Option<Self> {
        match s.to_lowercase().as_str() {
            "function" => Some(KeywordType::Function),
            "statement" => Some(KeywordType::Statement),
            "method" => Some(KeywordType::Method),
            "property" => Some(KeywordType::Property),
            "attribute" => Some(KeywordType::Attribute),
            "event" => Some(KeywordType::Event),
            "option" => Some(KeywordType::Option),
            "phrase" => Some(KeywordType::Phrase),
            "widget" => Some(KeywordType::Widget),
            "type" => Some(KeywordType::Type),
            "operator" => Some(KeywordType::Operator),
            "handle" => Some(KeywordType::Handle),
            "system" => Some(KeywordType::System),
            "preprocessor" => Some(KeywordType::Preprocessor),
            _ => Some(KeywordType::Other(s.to_string())),
        }
    }
}

/// Combined keyword information from both sources
#[derive(Debug, Clone)]
pub struct Keyword {
    pub name: String,
    pub reserved: bool,
    pub min_abbreviation: Option<String>,
    pub keyword_type: Option<KeywordType>,
    pub doc_url: Option<String>,
}

impl Keyword {
    /// Convert keyword name to a valid Rust PascalCase identifier
    fn to_variant_name(&self) -> String {
        let name = &self.name;

        // Handle special single-character operators/punctuation
        match name.as_str() {
            "+" => return "Plus".to_string(),
            "-" => return "Minus".to_string(),
            "*" => return "Star".to_string(),
            "/" => return "Slash".to_string(),
            "%" => return "Percent".to_string(),
            "=" => return "Equals".to_string(),
            "<" => return "LessThan".to_string(),
            ">" => return "GreaterThan".to_string(),
            "<=" => return "LessThanOrEqual".to_string(),
            ">=" => return "GreaterThanOrEqual".to_string(),
            "<>" => return "NotEqual".to_string(),
            "+=" => return "PlusEquals".to_string(),
            "-=" => return "MinusEquals".to_string(),
            "*=" => return "StarEquals".to_string(),
            "/=" => return "SlashEquals".to_string(),
            ":" => return "Colon".to_string(),
            "::" => return "DoubleColon".to_string(),
            "." => return "Period".to_string(),
            "?" => return "Question".to_string(),
            "@" => return "At".to_string(),
            "[" => return "LeftBracket".to_string(),
            "]" => return "RightBracket".to_string(),
            "{" => return "LeftBrace".to_string(),
            "}" => return "RightBrace".to_string(),
            "(" => return "LeftParen".to_string(),
            ")" => return "RightParen".to_string(),
            "," => return "Comma".to_string(),
            "^" => return "Caret".to_string(),
            "~" => return "Tilde".to_string(),
            _ => {}
        }

        // Convert ABL keyword to PascalCase
        // e.g., "DEFINE" -> "Define", "AUTO-RETURN" -> "AutoReturn"
        let mut result = String::new();
        let mut capitalize_next = true;

        for ch in name.chars() {
            if ch == '-' || ch == '_' || ch == ' ' {
                capitalize_next = true;
            } else if ch == '&' {
                // Preprocessor directives start with &
                result.push_str("Preproc");
                capitalize_next = true;
            } else if ch.is_alphanumeric() {
                if capitalize_next {
                    result.push(ch.to_ascii_uppercase());
                    capitalize_next = false;
                } else {
                    result.push(ch.to_ascii_lowercase());
                }
            } else {
                // Skip other special characters
                capitalize_next = true;
            }
        }

        // Handle edge cases where result might start with a digit
        if result
            .chars()
            .next()
            .map(|c| c.is_ascii_digit())
            .unwrap_or(false)
        {
            result = format!("Kw{}", result);
        }

        if result.is_empty() {
            return "Unknown".to_string();
        }

        // Handle Rust reserved keywords by adding "Kw" prefix
        let rust_keywords = [
            "As", "Async", "Await", "Box", "Break", "Const", "Continue", "Crate", "Dyn", "Else",
            "Enum", "Extern", "False", "Fn", "For", "If", "Impl", "In", "Let", "Loop", "Match",
            "Mod", "Move", "Mut", "Pub", "Ref", "Return", "Self", "Static", "Struct", "Super",
            "Trait", "True", "Type", "Unsafe", "Use", "Where", "While", "Yield",
        ];

        if rust_keywords.contains(&result.as_str()) {
            format!("Kw{}", result)
        } else {
            result
        }
    }

    /// Check if this is a punctuation/operator (single special char or symbol combo)
    fn is_punctuation(&self) -> bool {
        let name = &self.name;
        matches!(
            name.as_str(),
            "+" | "-"
                | "*"
                | "/"
                | "%"
                | "="
                | "<"
                | ">"
                | "<="
                | ">="
                | "<>"
                | "+="
                | "-="
                | "*="
                | "/="
                | ":"
                | "::"
                | "."
                | "?"
                | "@"
                | "["
                | "]"
                | "{"
                | "}"
                | "("
                | ")"
                | ","
                | "^"
                | "~"
        )
    }

    /// Check if this is a preprocessor directive
    fn is_preprocessor(&self) -> bool {
        self.name.starts_with('&') || self.name.starts_with("{&")
    }
}

/// Parse the Progress reserved keywords file
/// Format: "  KEYWORD NAME                    ABBREV"
/// - Header line is skipped
/// - Keywords and abbreviations can contain single spaces
/// - Columns are separated by 2+ consecutive spaces
/// - All keywords in this file are reserved
pub fn parse_reserved_keywords(path: &Path) -> Vec<Keyword> {
    let content = fs::read_to_string(path).expect("Failed to read reserved keywords file");
    let mut keywords = Vec::new();

    for line in content.lines().skip(1) {
        // Skip header line
        let line = line.trim();
        if line.is_empty() {
            continue;
        }

        // Split on 2+ consecutive spaces to handle keywords with single spaces
        // e.g., "ACTIVE FORM                     " -> ["ACTIVE FORM"]
        // e.g., "AUTO RETURN                     AUTO RET" -> ["AUTO RETURN", "AUTO RET"]
        let parts: Vec<&str> = line.splitn(2, "  ").collect();

        let name = parts
            .first()
            .map(|s| s.trim().to_string())
            .unwrap_or_default();
        let min_abbreviation = parts
            .get(1)
            .map(|s| s.trim())
            .filter(|s| !s.is_empty())
            .map(|s| s.to_string());

        if !name.is_empty() {
            keywords.push(Keyword {
                name,
                reserved: true, // All keywords in this file are reserved
                min_abbreviation,
                keyword_type: None, // Will be enriched from JSON
                doc_url: None,      // Will be enriched from JSON
            });
        }
    }

    keywords
}

/// Parse JSON file to extract keyword types and URLs
pub fn parse_json(path: &Path) -> HashMap<String, (KeywordType, String)> {
    let content = fs::read_to_string(path).expect("Failed to read JSON file");
    let entries: Vec<JsonEntry> = serde_json::from_str(&content).expect("Failed to parse JSON");

    let mut keyword_info = HashMap::new();

    fn process_entries(entries: &[JsonEntry], info: &mut HashMap<String, (KeywordType, String)>) {
        for entry in entries {
            if let Some((name, kw_type)) = KeywordType::from_title(&entry.title) {
                info.insert(name, (kw_type, entry.url.clone()));
            }
            process_entries(&entry.child_entries, info);
        }
    }

    process_entries(&entries, &mut keyword_info);
    keyword_info
}

/// Collect the names of every built-in function from the JSON index.
///
/// This walks the raw entries and keeps **every** name whose title ends in
/// "` function`", independent of [`parse_json`]'s collapsed one-type-per-name
/// map. That distinction matters: many built-in functions share a name with a
/// statement or attribute (`ENTRY`, `LENGTH`, `AVAILABLE`, `NUM-ENTRIES`, ...),
/// and the collapsed map would drop the function role for those. Names are
/// returned uppercased.
pub fn parse_builtin_functions(path: &Path) -> Vec<String> {
    let content = fs::read_to_string(path).expect("Failed to read JSON file");
    let entries: Vec<JsonEntry> = serde_json::from_str(&content).expect("Failed to parse JSON");

    let mut names: HashSet<String> = HashSet::new();

    fn walk(entries: &[JsonEntry], names: &mut HashSet<String>) {
        for entry in entries {
            // `NEW function (classes)` carries a parenthesised qualifier after
            // the word "function"; drop it so the title ends in " function".
            let title = entry.title.trim();
            let stem = title
                .split_once(" function (")
                .map(|(stem, _)| format!("{stem} function"));
            let title = stem.as_deref().unwrap_or(title);
            if let Some(name) = title.strip_suffix(" function") {
                let name = name.trim();
                // ABL identifiers never contain whitespace, so a multi-word
                // stem (e.g. "DEFINED preprocessor function", "NOT ENTERED
                // function") is a documentation phrase, not a callable name —
                // skip it rather than admit an unmatchable junk entry.
                if !name.is_empty() && !name.contains(char::is_whitespace) {
                    names.insert(name.to_uppercase());
                }
            }
            walk(&entry.child_entries, names);
        }
    }

    walk(&entries, &mut names);
    names.into_iter().collect()
}

/// Enrich reserved keywords with type info from JSON
pub fn enrich_keywords(
    keywords: Vec<Keyword>,
    json_info: &HashMap<String, (KeywordType, String)>,
) -> Vec<Keyword> {
    keywords
        .into_iter()
        .map(|mut kw| {
            let name_upper = kw.name.to_uppercase();
            if let Some((kt, url)) = json_info.get(&name_upper) {
                kw.keyword_type = Some(kt.clone());
                kw.doc_url = Some(url.clone());
            }
            kw
        })
        .collect()
}

/// Find alternate forms (space ↔ hyphen) for keywords by checking if JSON has the other form
/// Returns a map from keyword name (uppercase) to its alternate form (if exists in JSON)
pub fn find_alternate_forms(
    keywords: &[Keyword],
    json_info: &HashMap<String, (KeywordType, String)>,
) -> HashMap<String, String> {
    let mut alternates = HashMap::new();

    // Build a set of all JSON keyword names for quick lookup
    let json_names: HashSet<String> = json_info.keys().cloned().collect();

    for kw in keywords {
        let name_upper = kw.name.to_uppercase();

        // Check if this keyword has a space that could be a hyphen in JSON
        if name_upper.contains(' ') {
            let hyphenated = name_upper.replace(' ', "-");
            if json_names.contains(&hyphenated) {
                alternates.insert(name_upper.clone(), hyphenated);
            }
        }
        // Check if this keyword has a hyphen that could be a space in JSON
        else if name_upper.contains('-') {
            let spaced = name_upper.replace('-', " ");
            if json_names.contains(&spaced) {
                alternates.insert(name_upper.clone(), spaced);
            }
        }
    }

    alternates
}

/// Load overrides from TOML file
pub fn load_overrides(path: &Path) -> Option<OverrideFile> {
    if !path.exists() {
        return None;
    }

    let content = fs::read_to_string(path).ok()?;
    toml::from_str(&content).ok()
}

/// Apply overrides to keyword list
pub fn apply_overrides(keywords: &mut Vec<Keyword>, overrides: &OverrideFile) {
    // Build a map for quick lookup by uppercase name
    let mut keyword_map: HashMap<String, usize> = keywords
        .iter()
        .enumerate()
        .map(|(i, kw)| (kw.name.to_uppercase(), i))
        .collect();

    // Process removals first
    for remove in &overrides.remove {
        let name_upper = remove.name.to_uppercase();
        if let Some(&idx) = keyword_map.get(&name_upper) {
            // Mark for removal by setting name to empty (we'll filter later)
            keywords[idx].name.clear();
        }
    }

    // Process overrides
    for ov in &overrides.r#override {
        let name_upper = ov.name.to_uppercase();
        if let Some(&idx) = keyword_map.get(&name_upper) {
            let kw = &mut keywords[idx];
            if let Some(reserved) = ov.reserved {
                kw.reserved = reserved;
            }
            if let Some(ref kt_str) = ov.keyword_type {
                kw.keyword_type = KeywordType::from_str(kt_str);
            }
            if let Some(ref abbrev) = ov.min_abbreviation {
                kw.min_abbreviation = if abbrev.is_empty() {
                    None
                } else {
                    Some(abbrev.clone())
                };
            }
            if let Some(ref url) = ov.doc_url {
                kw.doc_url = Some(url.clone());
            }
        }
    }

    // Process additions
    for add in &overrides.add {
        let name_upper = add.name.to_uppercase();

        // Skip if already exists
        if keyword_map.contains_key(&name_upper) {
            continue;
        }

        let keyword = Keyword {
            name: add.name.clone(),
            reserved: add.reserved,
            min_abbreviation: if add
                .min_abbreviation
                .as_ref()
                .map(|s| s.is_empty())
                .unwrap_or(true)
            {
                None
            } else {
                add.min_abbreviation.clone()
            },
            keyword_type: add
                .keyword_type
                .as_ref()
                .and_then(|s| KeywordType::from_str(s)),
            doc_url: add.doc_url.clone(),
        };

        keyword_map.insert(name_upper, keywords.len());
        keywords.push(keyword);
    }

    // Remove entries marked for deletion (empty names)
    keywords.retain(|kw| !kw.name.is_empty());
}

/// Generate the Kind enum for the lexer
pub fn generate_kind_enum(keywords: &[Keyword]) -> String {
    let mut output = String::new();

    output.push_str("/// Token types for the ABL lexer\n");
    output.push_str("/// Generated by oxabl_codegen\n");
    output.push_str("#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]\n");
    output.push_str("pub enum Kind {\n");

    // Special tokens first
    output.push_str("    // Special tokens\n");
    output.push_str("    Eof,\n");
    output.push_str("    Invalid,\n");
    output.push_str("    Identifier,\n");
    output.push_str("    Comment,\n");
    output
        .push_str("    /// Synthetic token emitted at end-of-line during `&DEFINE` directives.\n");
    output.push_str("    PreprocEnd,\n");
    output.push('\n');

    // Literals (suffixed with "Literal" to avoid collision with ABL type keywords)
    output.push_str("    // Literals\n");
    output.push_str("    IntegerLiteral,\n");
    output.push_str("    BigIntLiteral,\n");
    output.push_str("    DecimalLiteral,\n");
    output.push_str("    /// A date constant (`mm/dd/yy`, `mm/dd/yyyy`, `mm/dd`).\n");
    output.push_str("    DateLiteral,\n");
    output.push_str("    StringLiteral,\n");
    output.push('\n');

    // Collect keywords by category, tracking seen variant names to avoid duplicates
    let mut seen_variants: HashSet<String> = HashSet::new();

    // Add special tokens we've already defined
    for name in [
        "Eof",
        "Invalid",
        "Identifier",
        "Comment",
        "PreprocEnd",
        "IntegerLiteral",
        "BigIntLiteral",
        "DecimalLiteral",
        "DateLiteral",
        "StringLiteral",
    ] {
        seen_variants.insert(name.to_string());
    }

    let mut punctuation = Vec::new();
    let mut preprocessor = Vec::new();
    let mut functions = Vec::new();
    let mut statements = Vec::new();
    let mut methods = Vec::new();
    let mut properties = Vec::new();
    let mut attributes = Vec::new();
    let mut events = Vec::new();
    let mut options = Vec::new();
    let mut phrases = Vec::new();
    let mut widgets = Vec::new();
    let mut types = Vec::new();
    let mut operators = Vec::new();
    let mut handles = Vec::new();
    let mut other_keywords = Vec::new();

    for kw in keywords {
        let variant = kw.to_variant_name();

        if seen_variants.contains(&variant) {
            continue;
        }
        seen_variants.insert(variant.clone());

        let entry = format!("    {},\n", variant);

        if kw.is_punctuation() {
            punctuation.push(entry);
        } else if kw.is_preprocessor() {
            preprocessor.push(entry);
        } else if let Some(ref kt) = kw.keyword_type {
            match kt {
                KeywordType::Function => functions.push(entry),
                KeywordType::Statement => statements.push(entry),
                KeywordType::Method => methods.push(entry),
                KeywordType::Property => properties.push(entry),
                KeywordType::Attribute => attributes.push(entry),
                KeywordType::Event => events.push(entry),
                KeywordType::Option => options.push(entry),
                KeywordType::Phrase => phrases.push(entry),
                KeywordType::Widget => widgets.push(entry),
                KeywordType::Type => types.push(entry),
                KeywordType::Operator => operators.push(entry),
                KeywordType::Handle => handles.push(entry),
                _ => other_keywords.push(entry),
            }
        } else {
            other_keywords.push(entry);
        }
    }

    // Write each category
    let categories = [
        ("Punctuation", &punctuation),
        ("Operators", &operators),
        ("Preprocessor directives", &preprocessor),
        ("Statements", &statements),
        ("Functions", &functions),
        ("Methods", &methods),
        ("Properties", &properties),
        ("Attributes", &attributes),
        ("Events", &events),
        ("Options", &options),
        ("Phrases", &phrases),
        ("Widgets", &widgets),
        ("Types", &types),
        ("Handles", &handles),
        ("Other keywords", &other_keywords),
    ];

    for (name, items) in categories {
        if !items.is_empty() {
            output.push_str(&format!("    // {}\n", name));
            for item in items {
                output.push_str(item);
            }
            output.push('\n');
        }
    }

    // Special non-keyword tokens used by the lexer for structural constructs
    output
        .push_str("    // Include file references (added by codegen, not from keyword sources)\n");
    output.push_str(
        "    /// Include file reference: {file.i}, {file.i args}, {file.i &name=value}\n",
    );
    output.push_str("    IncludeReference,\n");
    output.push_str("    /// Include positional argument reference: {0}, {1}, {2}, etc.\n");
    output.push_str("    IncludeArgReference,\n");
    output.push_str("}\n");
    output.push_str(&generate_kind_list(&output));
    output
}

/// `Kind::COUNT` and `Kind::ALL`, read from the variant lines of the generated
/// enum, so a table indexed by `kind as usize` can be built at compile time.
fn generate_kind_list(enum_text: &str) -> String {
    let variants: Vec<&str> = enum_text
        .lines()
        .filter_map(|line| line.strip_prefix("    ")?.strip_suffix(','))
        .filter(|name| name.bytes().all(|b| b.is_ascii_alphanumeric()))
        .collect();
    let mut output = String::new();
    output.push_str("\nimpl Kind {\n");
    output.push_str("    /// The number of kinds.\n");
    output.push_str(&format!(
        "    pub const COUNT: usize = {};\n\n",
        variants.len()
    ));
    output
        .push_str("    /// Every kind, in the order of the enum: `Kind::ALL[k as usize] == k`.\n");
    output.push_str("    pub const ALL: [Kind; Kind::COUNT] = [\n");
    for variant in &variants {
        output.push_str(&format!("        Kind::{variant},\n"));
    }
    output.push_str("    ];\n");
    output.push_str("}\n\n");
    output.push_str("const _: () = {\n");
    output.push_str("    let mut index = 0;\n");
    output.push_str("    while index < Kind::COUNT {\n");
    output.push_str("        assert!(Kind::ALL[index] as usize == index);\n");
    output.push_str("        index += 1;\n");
    output.push_str("    }\n");
    output.push_str("    // `IncludeArgReference` is the last kind of the enum, so no kind\n");
    output.push_str("    // follows the ones that `ALL` holds.\n");
    output.push_str("    assert!(Kind::IncludeArgReference as usize + 1 == Kind::COUNT);\n");
    output.push_str("};\n");
    output
}

/// Generate the complete build.rs file with atom list
pub fn generate_build_rs(keywords: &[Keyword]) -> String {
    let mut output = String::new();

    // File header
    output.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n");
    output.push_str("use std::env;\n");
    output.push_str("use std::path::Path;\n\n");
    output
        .push_str("// Generated static atom list; length is bounded by the ABL keyword catalog.\n");
    output.push_str("#[allow(clippy::too_many_lines)]\n");
    output.push_str("fn main() -> Result<(), Box<dyn std::error::Error>> {\n");

    // Atom list content
    output.push_str(
        "    string_cache_codegen::AtomType::new(\"oxabl_atom::OxablAtom\", \"atom!\")\n",
    );
    output.push_str("        .atoms(&[\n");

    // Collect unique strings - lowercase versions of keywords for case-insensitive matching
    let mut atoms: Vec<String> = Vec::new();
    let mut seen: HashSet<String> = HashSet::new();

    for kw in keywords {
        // Add lowercase version for matching
        let lower = kw.name.to_lowercase();
        if !seen.contains(&lower) {
            seen.insert(lower.clone());
            atoms.push(lower);
        }

        // Also add the abbreviation if present
        if let Some(ref abbrev) = kw.min_abbreviation {
            let abbrev_lower = abbrev.to_lowercase();
            if !seen.contains(&abbrev_lower) {
                seen.insert(abbrev_lower.clone());
                atoms.push(abbrev_lower);
            }
        }
    }

    // Sort for consistent output
    atoms.sort();

    // Write in chunks of reasonable line length
    for atom in &atoms {
        // Escape the string for Rust
        let escaped = atom.replace('\\', "\\\\").replace('"', "\\\"");
        output.push_str(&format!("            \"{}\",\n", escaped));
    }

    output.push_str("        ])\n");
    output.push_str(
        "        .write_to_file(&Path::new(&env::var(\"OUT_DIR\")?).join(\"oxabl_atom.rs\"))?;\n",
    );
    output.push_str("    Ok(())\n");
    output.push_str("}\n");

    output
}

/// Generate the table of keyword spellings that the lexer's matcher hashes.
/// The `alternates` map contains keywords that have both space and hyphen forms
/// (e.g., "ACTIVE WINDOW" -> "ACTIVE-WINDOW" if both exist in sources)
pub fn generate_keyword_match(
    keywords: &[Keyword],
    alternates: &HashMap<String, String>,
) -> String {
    let mut output = String::new();

    // Track all string -> Kind mappings, detecting collisions
    let mut match_to_kind: HashMap<String, String> = HashMap::new();
    let mut collisions: Vec<(String, String, String)> = Vec::new();

    // Helper to add a match string, checking for collisions
    let mut add_match = |match_str: String, variant: &str| {
        if let Some(existing) = match_to_kind.get(&match_str) {
            if existing != variant {
                collisions.push((match_str, existing.clone(), variant.to_string()));
            }
        } else {
            match_to_kind.insert(match_str, variant.to_string());
        }
    };

    for kw in keywords {
        // Skip punctuation - handled separately in lexer
        if kw.is_punctuation() {
            continue;
        }

        let variant = kw.to_variant_name();
        let lower = kw.name.to_lowercase();
        let name_upper = kw.name.to_uppercase();

        // Determine the minimum length for prefix matching
        let min_len = if let Some(ref abbrev) = kw.min_abbreviation {
            abbrev.len()
        } else {
            // No abbreviation means exact match only
            lower.len()
        };

        // Generate all valid prefixes from min_len to full length
        for len in min_len..=lower.len() {
            let prefix = &lower[..len];
            add_match(prefix.to_string(), &variant);
        }

        // If this keyword has an alternate form (space ↔ hyphen), generate those prefixes too
        if let Some(alternate_upper) = alternates.get(&name_upper) {
            let alternate_lower = alternate_upper.to_lowercase();

            // Use the same min_len logic for the alternate form
            // The abbreviation applies to both forms
            for len in min_len..=alternate_lower.len() {
                // Make sure we don't go past the string length
                if len <= alternate_lower.len() {
                    let prefix = &alternate_lower[..len];
                    add_match(prefix.to_string(), &variant);
                }
            }
        }
    }

    // Report collisions to stderr during codegen
    for (prefix, kind1, kind2) in &collisions {
        eprintln!(
            "Warning: abbreviation collision for \"{}\": {} vs {}",
            prefix, kind1, kind2
        );
    }

    output.push_str(&spelling_table(&match_to_kind));
    output
}

/// The table of keyword spellings that `oxabl_lexer`'s `keywords.rs` builds
/// its hash table from at compile time: each spelling in lower case with its
/// kind, sorted by spelling.
fn spelling_table(match_to_kind: &HashMap<String, String>) -> String {
    assert!(
        match_to_kind.keys().all(|s| !s.is_empty()
            && s.len() <= 64
            && s.is_ascii()
            && *s == s.to_ascii_lowercase()),
        "every spelling is lower case ASCII of 1 to 64 bytes"
    );
    let mut spellings: Vec<(&String, &String)> = match_to_kind.iter().collect();
    spellings.sort();
    let mut output = String::new();
    output
        .push_str("/// Every keyword spelling, in lower case, with its kind: each name from its\n");
    output
        .push_str("/// shortest abbreviation to its full length. `keywords.rs` builds the hash\n");
    output.push_str("/// table of the keyword matcher from it at compile time.\n");
    output.push_str(&format!(
        "pub(crate) static SPELLINGS: [(&[u8], Kind); {}] = [\n",
        spellings.len()
    ));
    for (spelling, kind) in spellings {
        let escaped = spelling.replace('\\', "\\\\").replace('"', "\\\"");
        output.push_str(&format!("    (b\"{escaped}\", Kind::{kind}),\n"));
    }
    output.push_str("];\n");
    output
}

/// Generate the callable.rs file with is_callable_kind function
/// This function returns true for Kind::Identifier and all built-in function keywords
pub fn generate_callable_rs(keywords: &[Keyword]) -> String {
    let mut output = String::new();

    // File header
    output.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n\n");
    output.push_str("use crate::Kind;\n\n");

    // Collect all function keywords
    let mut function_variants: Vec<String> = keywords
        .iter()
        .filter(|kw| matches!(kw.keyword_type, Some(KeywordType::Function)))
        .map(|kw| kw.to_variant_name())
        .collect();

    // Sort for consistent output
    function_variants.sort();
    function_variants.dedup();

    // Generate the function
    output.push_str(
        "/// Returns true if the given Kind can be used as a callable (function call position).\n",
    );
    output.push_str("/// This includes user-defined identifiers and all built-in ABL functions.\n");
    output.push_str("///\n");
    output.push_str("/// # Example\n");
    output.push_str("/// ```ignore\n");
    output.push_str("/// // These are callable:\n");
    output.push_str("/// // - myFunction()     -> Kind::Identifier\n");
    output.push_str("/// // - NOW()            -> Kind::Now\n");
    output.push_str("/// // - TRIM(x)          -> Kind::Trim\n");
    output.push_str("/// ```\n");
    output.push_str("#[inline]\n");
    output.push_str("pub const fn is_callable_kind(kind: Kind) -> bool {\n");
    output.push_str("    matches!(\n");
    output.push_str("        kind,\n");
    output.push_str("        Kind::Identifier\n");

    for variant in &function_variants {
        output.push_str(&format!("            | Kind::{}\n", variant));
    }

    output.push_str("    )\n");
    output.push_str("}\n\n");

    // Also generate a list of callable kinds for reference/debugging
    output.push_str("/// List of all callable Kind variants (excluding Identifier).\n");
    output.push_str("/// Useful for documentation and testing.\n");
    output.push_str("pub const CALLABLE_FUNCTION_KINDS: &[Kind] = &[\n");

    for variant in &function_variants {
        output.push_str(&format!("    Kind::{},\n", variant));
    }

    output.push_str("];\n");

    output
}

/// Generate the `builtins.rs` file with the built-in ABL function registry.
///
/// Unlike the other generators this is driven directly off the JSON keyword
/// index (`json_info`) rather than the reserved-keyword list, because most
/// built-in functions (`LENGTH`, `SUBSTRING`, `ROUND`, `STRING`, ...) are **not**
/// reserved words and therefore never appear in `abl_reserved_keywords.txt`.
/// `function_names` is the set collected by [`parse_builtin_functions`]; names
/// are emitted ASCII-lowercased and sorted so the lookup is a `binary_search`.
///
/// Nineteen built-in functions are **also** reserved keywords with a documented
/// minimum abbreviation (`AVAILABLE` → `AVAIL`, `TERMINAL` → `TERM`, ...), and
/// ABL source may legally call them by any prefix down to that minimum. For
/// those, every prefix from `min_abbreviation` up to (but excluding) the full
/// name is registered as well — the full name itself already comes from
/// `function_names`. Membership in the built-in set is tested against the
/// uppercased `function_names`, **not** `keyword_type`: the collapsed
/// one-type-per-name map drops the function role for homonyms like `AVAILABLE`
/// and `TERMINAL`, so filtering on `KeywordType::Function` would lose them.
pub fn generate_builtins_rs(function_names: &[String], keywords: &[Keyword]) -> String {
    let mut names: Vec<String> = function_names.iter().map(|n| n.to_lowercase()).collect();

    // Expand documented abbreviations for built-in functions that are also
    // reserved keywords (e.g. AVAILABLE -> avail, availa, availab, ...).
    let builtin_upper: HashSet<&str> = function_names.iter().map(|n| n.as_str()).collect();
    for kw in keywords {
        let Some(ref abbrev) = kw.min_abbreviation else {
            continue;
        };
        if !builtin_upper.contains(kw.name.to_uppercase().as_str()) {
            continue;
        }
        let lower = kw.name.to_ascii_lowercase();
        for len in abbrev.len()..lower.len() {
            names.push(lower[..len].to_string());
        }
    }

    // Unreserved built-in functions with documented min abbreviations from the
    // Progress keyword index. Reserved-keyword expansion above cannot see these
    // because they never appear in abl_reserved_keywords.txt. Emit every legal
    // prefix from min..full (same algorithm as reserved abbrevs). Also covers
    // the former one-off `substr` entry (#58 E3 / second-pass MAX/MIN/ABS).
    // Only expand when the full name is already in the function set.
    for &(full, abbrev) in UNRESERVED_FUNCTION_ABBREVS {
        if !builtin_upper.contains(full.to_uppercase().as_str()) {
            continue;
        }
        for len in abbrev.len()..full.len() {
            names.push(full[..len].to_string());
        }
    }

    // VALUE is a reserved phrase used in call position (`VALUE(expr)`,
    // `RUN VALUE(...)`, etc.) but is not listed as a "function" in the JSON
    // index, so parse_builtin_functions never admits it. Register the full
    // name so expression-position VALUE(...) does not fire LINT0001 (#58).
    // DYNAMIC-NEW is a function in expression position but is indexed as a
    // statement, so it is registered by hand like VALUE.
    names.extend(PHRASE_FUNCTIONS.iter().map(|n| n.to_string()));

    // Functions that real code calls but the function index does not list.
    names.extend(UNINDEXED_FUNCTIONS.iter().map(|n| n.to_string()));

    names.sort();
    names.dedup();

    let mut output = String::new();
    output.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n\n");
    output.push_str(
        "//! Built-in ABL function registry.\n\
         //!\n\
         //! Sourced from every `<NAME> function` entry in the ABL keyword\n\
         //! documentation index. Used by the semantic resolver so that calls to\n\
         //! built-in functions (`LENGTH`, `ENTRY`, `SUBSTRING`, ...) resolve as\n\
         //! defined instead of surfacing as `undefined-symbol` diagnostics.\n\
         //! Reserved-keyword functions with a documented minimum abbreviation\n\
         //! (`AVAILABLE` -> `AVAIL`, ...) are registered under every legal\n\
         //! prefix, not just the full name.\n\n",
    );

    output.push_str(&format!(
        "/// Sorted, ASCII-lowercased names of all built-in ABL functions ({} entries).\n",
        names.len()
    ));
    output.push_str("pub static BUILTIN_FUNCTIONS: &[&str] = &[\n");
    for name in &names {
        let escaped = name.replace('\\', "\\\\").replace('"', "\\\"");
        output.push_str(&format!("    \"{}\",\n", escaped));
    }
    output.push_str("];\n\n");

    output.push_str(
        "/// Returns `true` if `name` is a built-in ABL function.\n\
         ///\n\
         /// `name` must already be ASCII-lowercased (callers pass folded atoms).\n\
         #[inline]\n\
         pub fn is_builtin_function(name: &str) -> bool {\n\
         \x20   BUILTIN_FUNCTIONS.binary_search(&name).is_ok()\n\
         }\n",
    );

    output
}

/// Generate the `reserved.rs` file with every official reserved ABL keyword
/// spelling a schema name cannot use.
///
/// The source is the official reserved list before the TOML overrides: those
/// overrides also mark words reserved for the lexer's own needs, but a user
/// table or field may still have such a name. Multi-word keywords, operators
/// and preprocessor directives are not names. A documented minimum
/// abbreviation adds every legal prefix of its keyword.
pub fn generate_reserved_rs(keywords: &[Keyword]) -> String {
    let mut names: Vec<String> = Vec::new();
    for keyword in keywords {
        if !is_name_word(&keyword.name) {
            continue;
        }
        let full = keyword.name.to_ascii_lowercase();
        if let Some(abbreviation) = keyword.min_abbreviation.as_deref()
            && abbreviation.len() <= full.len()
            && full[..abbreviation.len()].eq_ignore_ascii_case(abbreviation)
        {
            for length in abbreviation.len()..full.len() {
                names.push(full[..length].to_string());
            }
        }
        names.push(full);
    }
    names.sort();
    names.dedup();

    let mut output = String::new();
    output.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n\n");
    output.push_str("//! Official reserved ABL keywords that cannot be a schema name.\n\n");
    output.push_str(&format!(
        "/// Sorted, ASCII-lowercased reserved keyword spellings ({} entries).\n",
        names.len()
    ));
    output.push_str("pub static RESERVED_KEYWORDS: &[&str] = &[\n");
    for name in &names {
        output.push_str(&format!("    \"{name}\",\n"));
    }
    output.push_str("];\n\n");
    output.push_str(
        "/// Returns `true` if `word` is an official reserved ABL keyword or a legal\n\
         /// abbreviation of one, in any ASCII case.\n\
         pub fn is_reserved_keyword(word: &str) -> bool {\n\
         \x20   const MAX_KEYWORD_LEN: usize = 64;\n\
         \x20   let bytes = word.as_bytes();\n\
         \x20   if bytes.is_empty() || bytes.len() > MAX_KEYWORD_LEN || !word.is_ascii() {\n\
         \x20       return false;\n\
         \x20   }\n\
         \x20   let mut folded = [0_u8; MAX_KEYWORD_LEN];\n\
         \x20   for (slot, byte) in folded.iter_mut().zip(bytes) {\n\
         \x20       *slot = byte.to_ascii_lowercase();\n\
         \x20   }\n\
         \x20   RESERVED_KEYWORDS\n\
         \x20       .binary_search_by(|entry| entry.as_bytes().cmp(&folded[..bytes.len()]))\n\
         \x20       .is_ok()\n\
         }\n",
    );
    output
}

/// Whether an official keyword spelling is one ABL name: an ASCII letter first,
/// then the characters a schema name may contain. Multi-word keywords, `&`
/// directives and operators are not names.
fn is_name_word(name: &str) -> bool {
    let mut bytes = name.bytes();
    let Some(first) = bytes.next() else {
        return false;
    };
    first.is_ascii_alphabetic()
        && bytes.all(|byte| byte.is_ascii_alphanumeric() || b"#$%&-_".contains(&byte))
}

/// One documented statement, built-in function or system handle.
struct DocEntry {
    words: Vec<String>,
    title: String,
    kind: &'static str,
    url: String,
}

/// The statements, built-in functions and system handles of the JSON index,
/// with their titles and documentation URLs. A title the source cannot match
/// word for word (`Assignment (=) statement`, `NEW function (classes)`) is left
/// out.
fn parse_keyword_docs(path: &Path) -> Vec<DocEntry> {
    let content = fs::read_to_string(path).expect("Failed to read JSON file");
    let entries: Vec<JsonEntry> = serde_json::from_str(&content).expect("Failed to parse JSON");

    fn walk(entries: &[JsonEntry], out: &mut Vec<DocEntry>) {
        for entry in entries {
            let title = entry.title.trim();
            let typed = [
                (" statement", "Statement"),
                (" function", "Function"),
                (" system handle", "SystemHandle"),
            ]
            .into_iter()
            .find_map(|(suffix, kind)| title.strip_suffix(suffix).map(|stem| (stem, kind)));
            if let Some((stem, kind)) = typed {
                // `IF...THEN...ELSE` is written with its first word.
                let stem = stem.split("...").next().unwrap_or(stem);
                let words: Vec<String> = stem
                    .split_whitespace()
                    .map(|word| word.trim_end_matches(',').to_uppercase())
                    .collect();
                let matchable = !words.is_empty()
                    && words.iter().all(|word| {
                        !word.is_empty()
                            && word
                                .chars()
                                .all(|c| c.is_ascii_alphanumeric() || matches!(c, '-' | '_' | '&'))
                    })
                    && (kind == "Statement" || words.len() == 1);
                if matchable {
                    out.push(DocEntry {
                        words,
                        title: title.to_string(),
                        kind,
                        url: entry.url.clone(),
                    });
                }
            }
            walk(&entry.child_entries, out);
        }
    }

    let mut out = Vec::new();
    walk(&entries, &mut out);
    out.sort_by(|a, b| (&a.words, a.kind, &a.title).cmp(&(&b.words, b.kind, &b.title)));
    out.dedup_by(|a, b| a.title == b.title);
    out
}

/// Generate the keyword documentation table that hover reads.
/// `reserved` is what the official keyword index reserves; `keywords` give
/// the abbreviations.
fn generate_keyword_docs_rs(
    entries: &[DocEntry],
    keywords: &[Keyword],
    reserved: &HashSet<String>,
) -> String {
    let escape = |s: &str| s.replace('\\', "\\\\").replace('"', "\\\"");
    let mut out = String::new();
    out.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n\n");
    out.push_str(
        "//! The statements, built-in functions and system handles of the ABL\n\
         //! keyword documentation index, with their titles and documentation URLs.\n\n",
    );
    out.push_str(
        "/// What a documentation entry describes.\n\
         #[derive(Debug, Clone, Copy, PartialEq, Eq)]\n\
         pub(crate) enum DocKind {\n\
         \x20   Statement,\n\
         \x20   Function,\n\
         \x20   SystemHandle,\n\
         }\n\n",
    );
    out.push_str(
        "/// One entry of the documentation index.\n\
         #[derive(Debug)]\n\
         pub(crate) struct KeywordDoc {\n\
         \x20   /// The words that start the construct, upper case.\n\
         \x20   pub words: &'static [&'static str],\n\
         \x20   pub title: &'static str,\n\
         \x20   pub kind: DocKind,\n\
         \x20   pub url: &'static str,\n\
         \x20   /// A reserved keyword: no user routine can have this name.\n\
         \x20   pub reserved: bool,\n\
         }\n\n",
    );
    out.push_str(&format!(
        "/// Sorted by words ({} entries).\npub(crate) static KEYWORD_DOCS: &[KeywordDoc] = &[\n",
        entries.len()
    ));
    for entry in entries {
        let is_reserved = entry.words.len() == 1 && reserved.contains(&entry.words[0]);
        let words: Vec<String> = entry
            .words
            .iter()
            .map(|word| format!("\"{}\"", escape(word)))
            .collect();
        out.push_str(&format!(
            "    KeywordDoc {{\n        words: &[{}],\n        title: \"{}\",\n        kind: DocKind::{},\n        url: \"{}\",\n        reserved: {},\n    }},\n",
            words.join(", "),
            escape(&entry.title),
            entry.kind,
            escape(&entry.url),
            is_reserved
        ));
    }
    out.push_str("];\n\n");

    // Every legal abbreviation of a documented function, to its full name.
    let functions: HashSet<String> = entries
        .iter()
        .filter(|entry| entry.kind == "Function")
        .map(|entry| entry.words[0].to_ascii_lowercase())
        .collect();
    let mut abbreviations: Vec<(String, String)> = Vec::new();
    let abbreviated = keywords.iter().filter_map(|kw| {
        kw.min_abbreviation
            .as_ref()
            .map(|abbrev| (kw.name.to_ascii_lowercase(), abbrev.to_ascii_lowercase()))
    });
    let unreserved = UNRESERVED_FUNCTION_ABBREVS
        .iter()
        .map(|(full, abbrev)| (full.to_string(), abbrev.to_string()));
    for (full, abbrev) in abbreviated.chain(unreserved) {
        if !functions.contains(&full) {
            continue;
        }
        for len in abbrev.len()..full.len() {
            abbreviations.push((full[..len].to_string(), full.clone()));
        }
    }
    abbreviations.sort();
    abbreviations.dedup_by(|a, b| a.0 == b.0);
    out.push_str(&format!(
        "/// Each abbreviation of a documented function, lower case, with its full\n\
         /// name; sorted ({} entries).\n\
         pub(crate) static FUNCTION_ABBREVIATIONS: &[(&str, &str)] = &[\n",
        abbreviations.len()
    ));
    for (abbrev, full) in &abbreviations {
        out.push_str(&format!(
            "    (\"{}\", \"{}\"),\n",
            escape(abbrev),
            escape(full)
        ));
    }
    out.push_str("];\n");
    out
}

/// Generate the complete kind.rs file (enum + keyword spelling table)
pub fn generate_kind_rs(keywords: &[Keyword], alternates: &HashMap<String, String>) -> String {
    let mut output = String::new();

    // File header
    output.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n\n");

    // Kind enum
    output.push_str(&generate_kind_enum(keywords));

    // Keyword spelling table
    output.push('\n');
    output.push_str(&generate_keyword_match(keywords, alternates));

    output
}

/// Generate `keyword_spelling.rs` for `oxabl_formatter`: a `Kind → canonical
/// full-form spelling` map for the keyword-abbreviation transform (U5).
///
/// Restricted to keywords that actually carry a `min_abbreviation` — the only
/// ones expansion applies to. This deliberately excludes punctuation/operator
/// aliases (which have no abbreviation), so a symbol `Kind` can never be
/// "expanded" into a word.
pub fn generate_formatter_spelling_rs(keywords: &[Keyword]) -> String {
    let mut out = String::new();
    out.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n\n");
    out.push_str(
        "//! Canonical (full-form) spelling of each abbreviable keyword `Kind`, used by\n",
    );
    out.push_str("//! the keyword-abbreviation transform (U5) to expand an abbreviation to its\n");
    out.push_str("//! full ABL form. Generated from the same keyword source as the lexer's\n");
    out.push_str("//! `Kind` enum, so the two stay in lock-step (the plan's \"reuse the lexer's\n");
    out.push_str("//! keyword knowledge\" path).\n\n");
    out.push_str("use oxabl_lexer::Kind;\n\n");
    out.push_str("/// The canonical uppercase full-form spelling for an abbreviable keyword\n");
    out.push_str("/// `Kind`, or `None` for any kind that has no abbreviated form (punctuation,\n");
    out.push_str("/// operators, literals, identifiers, and preprocessor/include refs).\n");
    out.push_str("pub(crate) fn canonical_keyword(kind: Kind) -> Option<&'static str> {\n");
    out.push_str("    match kind {\n");
    let mut seen: HashSet<String> = HashSet::new();
    for kw in keywords {
        if kw.min_abbreviation.is_none() {
            continue;
        }
        // Single-word, purely-alphabetic keywords only. Expanding such an
        // abbreviation to its full form re-lexes to the same single keyword
        // `Kind`, so it can never change token structure. Multi-word (space or
        // hyphen) and `&`-prefixed keywords are deliberately excluded — their
        // stored canonical spelling is not a safe drop-in for the abbreviated
        // token, and preprocessor refs must never be rewritten (the guard
        // compares them by source text).
        if !kw.name.chars().all(|c| c.is_ascii_alphabetic()) {
            continue;
        }
        let variant = kw.to_variant_name();
        if !seen.insert(variant.clone()) {
            continue;
        }
        let canonical = kw.name.to_uppercase();
        out.push_str(&format!(
            "        Kind::{variant} => Some(\"{canonical}\"),\n"
        ));
    }
    out.push_str("        _ => None,\n");
    out.push_str("    }\n}\n");
    out
}

/// Compile the checked-in handle index into the pipeline's handle tables.
fn write_handle_table() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let content = handle_table::read_index(&root.join(handle_table::JSON_PATH))
        .and_then(|index| handle_table::generate(&index))
        .unwrap_or_else(|e| {
            eprintln!("handle-table: {e}");
            std::process::exit(1);
        });
    if let Err(e) = write_generated_file(handle_table::TABLE_RS_PATH, &content) {
        eprintln!("handle-table: {e}");
        std::process::exit(1);
    }
}

/// Fill the grammar template (default `resources/abl.tmLanguage.template.json`)
/// and write the grammar. With no template argument it also writes the `.df`
/// grammar, from `resources/df.tmLanguage.template.json` and the keyword lists
/// of `crates/oxabl_schema/src/grammar.rs`.
fn write_grammar(resources_dir: &Path, template: Option<&str>) {
    let both = template.is_none();
    let template = template.map_or_else(
        || resources_dir.join("abl.tmLanguage.template.json"),
        |path| path.into(),
    );
    let content = grammar::generate(resources_dir, &template).unwrap_or_else(|e| {
        eprintln!("grammar: {e}");
        std::process::exit(1);
    });
    write_generated_file(GRAMMAR_PATH, &content).expect("Failed to write abl.tmLanguage.json");
    if both {
        write_df_grammar(resources_dir);
    }
}

/// Fill the `.df` grammar template and write the `.df` grammar. The keyword
/// lists come from the text of the schema parser's `grammar.rs`.
fn write_df_grammar(resources_dir: &Path) {
    let root = resources_dir.parent().unwrap_or(resources_dir);
    let template = resources_dir.join("df.tmLanguage.template.json");
    let source = root.join(DF_GRAMMAR_SOURCE);
    let content = df_grammar::generate(&template, &source).unwrap_or_else(|e| {
        eprintln!("grammar (df): {e}");
        std::process::exit(1);
    });
    if let Err(error) = write_generated_file(DF_GRAMMAR_PATH, &content) {
        eprintln!("grammar (df): {error}");
        std::process::exit(1);
    }
}

/// Write the reserved keyword table without adding an `expect` to a generated
/// file path: the codegen crate's ratchet counts those.
fn write_reserved(content: &str) {
    if let Err(error) = write_generated_file(RESERVED_RS_PATH, content) {
        eprintln!("reserved: {error}");
        std::process::exit(1);
    }
}

fn write_generated_file(relative_path: &str, content: &str) -> std::io::Result<()> {
    // Resolve path relative to workspace root
    let manifest_dir = env!("CARGO_MANIFEST_DIR");
    let workspace_root = Path::new(manifest_dir)
        .parent()
        .unwrap() // crates/
        .parent()
        .unwrap(); // workspace root

    let target_path = workspace_root.join(relative_path);

    eprintln!("Writing {} ({} bytes)", relative_path, content.len());
    fs::write(&target_path, content)?;
    eprintln!("  Done: {}", target_path.display());

    Ok(())
}

/// Where a snippet of the extension is valid, by its prefix. A snippet not
/// named here is a statement of a routine body or of a procedure file.
fn snippet_place(prefix: &str) -> &'static str {
    match prefix {
        "method" => "SnippetPlace::ClassBody",
        "class" => "SnippetPlace::ClassHeader",
        "proc" | "function" => "SnippetPlace::ProcedureFile",
        _ => "SnippetPlace::Statement",
    }
}

/// The server's snippet table, from the extension's `snippets/abl.json`: an
/// object that maps each prefix to its `description` and its `body` (one
/// string, or an array of lines), keywords in `<<...>>` markers.
fn generate_snippets_rs(json: &str) -> String {
    let doc: serde_json::Value = serde_json::from_str(json).expect("the snippets file is JSON");
    let entries = doc.as_object().expect("the snippets file is an object");
    let mut out = String::new();
    out.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n\n");
    out.push_str("//! The snippets of `clients/vscode/snippets/abl.json`, which the server\n");
    out.push_str("//! offers at a statement start (`cargo run -p oxabl_codegen -- snippets`).\n\n");
    out.push_str("use super::keywords::SnippetPlace;\n\n");
    out.push_str("/// One snippet: what the person types, what it does, and its body in VS Code\n");
    out.push_str("/// snippet syntax with each keyword in a `<<...>>` marker.\n");
    out.push_str("pub(crate) struct SnippetDef {\n");
    out.push_str("    pub prefix: &'static str,\n");
    out.push_str("    pub description: &'static str,\n");
    out.push_str("    pub body: &'static str,\n");
    out.push_str("    pub place: SnippetPlace,\n");
    out.push_str("}\n\n");
    out.push_str(&format!("/// By prefix ({} entries).\n", entries.len()));
    out.push_str("pub(crate) static SNIPPETS: &[SnippetDef] = &[\n");
    for (prefix, entry) in entries {
        let description = entry["description"]
            .as_str()
            .unwrap_or_else(|| panic!("snippet {prefix}: no description"));
        let body = match &entry["body"] {
            serde_json::Value::String(line) => line.clone(),
            serde_json::Value::Array(lines) => lines
                .iter()
                .map(|line| {
                    line.as_str()
                        .unwrap_or_else(|| panic!("snippet {prefix}: a line is not text"))
                })
                .collect::<Vec<_>>()
                .join("\n"),
            _ => panic!("snippet {prefix}: no body"),
        };
        out.push_str("    SnippetDef {\n");
        out.push_str(&format!("        prefix: {prefix:?},\n"));
        out.push_str(&format!("        description: {description:?},\n"));
        out.push_str(&format!("        body: {body:?},\n"));
        out.push_str(&format!("        place: {},\n", snippet_place(prefix)));
        out.push_str("    },\n");
    }
    out.push_str("];\n");
    out
}

fn write_snippets() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap();
    let json = fs::read_to_string(root.join(SNIPPETS_JSON_PATH)).expect("Failed to read abl.json");
    write_generated_file(SNIPPETS_RS_PATH, &generate_snippets_rs(&json))
        .expect("Failed to write snippets.rs");
}

fn main() {
    let args: Vec<String> = std::env::args().collect();

    let resources_dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap()
        .join("resources");

    let reserved_path = resources_dir.join("abl_reserved_keywords.txt");
    let json_path = resources_dir.join("abl_keyword_index.json");
    let overrides_path = resources_dir.join("keyword_overrides.toml");

    // Parse reserved keywords from the official Progress keyword index
    eprintln!(
        "Parsing reserved keywords from: {}",
        reserved_path.display()
    );
    let reserved_keywords = parse_reserved_keywords(&reserved_path);
    // Generate before the TOML overrides: those also mark words reserved for
    // the lexer, which a user routine or schema name may still use.
    let reserved_rs = generate_reserved_rs(&reserved_keywords);
    // What the language reserves, for the docs. The overrides mark keywords
    // reserved for the lexer, which a user routine may still be named.
    let official_reserved: HashSet<String> = reserved_keywords
        .iter()
        .map(|kw| kw.name.to_uppercase())
        .collect();
    eprintln!(
        "Found {} reserved keywords in official index",
        reserved_keywords.len()
    );

    // Parse JSON for type/URL enrichment (secondary source)
    eprintln!("Parsing JSON for type info from: {}", json_path.display());
    let json_info = parse_json(&json_path);
    eprintln!("Found {} typed entries in JSON", json_info.len());

    // Enrich reserved keywords with type info from JSON where available
    let mut keywords = enrich_keywords(reserved_keywords, &json_info);

    // Find alternate forms (space ↔ hyphen) by checking if JSON has the other form
    let alternates = find_alternate_forms(&keywords, &json_info);
    eprintln!(
        "Found {} keywords with alternate forms (space/hyphen variants)",
        alternates.len()
    );

    // Load and apply TOML overrides (operators, punctuation, etc.)
    if let Some(overrides) = load_overrides(&overrides_path) {
        let add_count = overrides.add.len();
        let override_count = overrides.r#override.len();
        let remove_count = overrides.remove.len();
        eprintln!(
            "Applying overrides: {} additions, {} modifications, {} removals",
            add_count, override_count, remove_count
        );
        apply_overrides(&mut keywords, &overrides);
    } else {
        eprintln!("No overrides file found at: {}", overrides_path.display());
    }

    // Check for command line arguments
    let command = args.get(1).map(|s| s.as_str()).unwrap_or("all");

    match command {
        "summary" => {
            // Print stats only, no file writing
            let reserved_count = keywords.iter().filter(|k| k.reserved).count();
            let with_abbrev = keywords
                .iter()
                .filter(|k| k.min_abbreviation.is_some())
                .count();
            let with_type = keywords.iter().filter(|k| k.keyword_type.is_some()).count();
            let function_count = keywords
                .iter()
                .filter(|k| matches!(k.keyword_type, Some(KeywordType::Function)))
                .count();

            println!("=== ABL Keyword Summary ===");
            println!("Total keywords: {}", keywords.len());
            println!("Reserved: {}", reserved_count);
            println!("With abbreviations: {}", with_abbrev);
            println!("With type info: {}", with_type);
            println!("Functions (callable): {}", function_count);
        }
        "kind" => {
            let content = generate_kind_rs(&keywords, &alternates);
            write_generated_file(KIND_RS_PATH, &content).expect("Failed to write kind.rs");
        }
        "atoms" => {
            let content = generate_build_rs(&keywords);
            write_generated_file(BUILD_RS_PATH, &content).expect("Failed to write build.rs");
        }
        "callable" => {
            let content = generate_callable_rs(&keywords);
            write_generated_file(CALLABLE_RS_PATH, &content).expect("Failed to write callable.rs");
        }
        "builtins" => {
            let function_names = parse_builtin_functions(&json_path);
            let content = generate_builtins_rs(&function_names, &keywords);
            write_generated_file(BUILTINS_RS_PATH, &content).expect("Failed to write builtins.rs");
        }
        "reserved" => write_reserved(&reserved_rs),
        "formatter-spelling" => {
            let content = generate_formatter_spelling_rs(&keywords);
            write_generated_file(FORMATTER_SPELLING_PATH, &content)
                .expect("Failed to write keyword_spelling.rs");
        }
        "keyword-docs" => {
            let entries = parse_keyword_docs(&json_path);
            let content = generate_keyword_docs_rs(&entries, &keywords, &official_reserved);
            write_generated_file(KEYWORD_DOCS_PATH, &content)
                .expect("Failed to write keyword_docs.rs");
        }
        "handle-table" => write_handle_table(),
        "snippets" => write_snippets(),
        "grammar" => write_grammar(&resources_dir, args.get(2).map(String::as_str)),
        "builtin-classes" => {
            let rest = args.iter().skip(2).cloned().collect::<Vec<_>>();
            if let Err(e) = progress_docs::run_builtin_classes(&rest) {
                eprintln!("builtin-classes: {e}");
                std::process::exit(1);
            }
        }
        "builtin-catalog" => {
            let rest = args.iter().skip(2).cloned().collect::<Vec<_>>();
            if let Err(e) = builtin_catalog::run_builtin_catalog(&rest) {
                eprintln!("builtin-catalog: {e}");
                std::process::exit(1);
            }
        }
        "builtin-catalog-table" => {
            let rest = args.iter().skip(2).cloned().collect::<Vec<_>>();
            if let Err(e) = oxabl_codegen::builtin_join::run_builtin_catalog_table(&rest) {
                eprintln!("builtin-catalog-table: {e}");
                std::process::exit(1);
            }
        }
        "builtin-reflect" => {
            let rest = args.iter().skip(2).cloned().collect::<Vec<_>>();
            if let Err(e) = builtin_reflect::run_builtin_reflect(&rest) {
                eprintln!("builtin-reflect: {e}");
                std::process::exit(1);
            }
        }
        "handles" => {
            let rest = args.iter().skip(2).cloned().collect::<Vec<_>>();
            if let Err(e) = progress_handles::run_handles(&rest) {
                eprintln!("handles: {e}");
                std::process::exit(1);
            }
        }
        "all" | "" => {
            // Default: write all generated files
            let kind_content = generate_kind_rs(&keywords, &alternates);
            write_generated_file(KIND_RS_PATH, &kind_content).expect("Failed to write kind.rs");

            let atoms_content = generate_build_rs(&keywords);
            write_generated_file(BUILD_RS_PATH, &atoms_content).expect("Failed to write build.rs");

            let callable_content = generate_callable_rs(&keywords);
            write_generated_file(CALLABLE_RS_PATH, &callable_content)
                .expect("Failed to write callable.rs");

            let function_names = parse_builtin_functions(&json_path);
            let builtins_content = generate_builtins_rs(&function_names, &keywords);
            write_generated_file(BUILTINS_RS_PATH, &builtins_content)
                .expect("Failed to write builtins.rs");

            write_reserved(&reserved_rs);

            let doc_entries = parse_keyword_docs(&json_path);
            let docs_content =
                generate_keyword_docs_rs(&doc_entries, &keywords, &official_reserved);
            write_generated_file(KEYWORD_DOCS_PATH, &docs_content)
                .expect("Failed to write keyword_docs.rs");

            write_handle_table();

            write_grammar(&resources_dir, None);

            write_snippets();

            eprintln!("\nAll files regenerated successfully.");
        }
        "match" => {
            // Deprecated - now part of "kind"
            eprintln!("Note: 'match' is now combined with 'kind'. Use 'kind' or 'all' instead.");
        }
        _ => {
            eprintln!("Unknown command: {}", command);
            eprintln!("Usage: cargo run -p oxabl_codegen [command]");
            eprintln!("Commands:");
            eprintln!("  all      - Write all generated files (default)");
            eprintln!("  kind     - Write kind.rs (enum + keyword spelling table)");
            eprintln!("  atoms    - Write build.rs (atom list)");
            eprintln!("  callable - Write callable.rs (is_callable_kind function)");
            eprintln!("  builtins - Write builtins.rs (built-in function registry)");
            eprintln!("  reserved - Write reserved.rs (schema name keyword table)");
            eprintln!("  keyword-docs - Write the pipeline's keyword documentation table (hover)");
            eprintln!(
                "  snippets - Write the server's snippet table from the extension's abl.json"
            );
            eprintln!("  handle-table - Write the pipeline's handle attribute and method tables");
            eprintln!("      from resources/progress_handles.json");
            eprintln!(
                "  grammar  - Write the VS Code grammar from resources/abl.tmLanguage.template.json"
            );
            eprintln!("      (an optional second argument names another template)");
            eprintln!("  summary  - Show statistics without writing files");
            eprintln!("  builtin-classes - Crawl the Progress ABL reference docs and write");
            eprintln!("      resources/progress_builtin_classes.json (merged from the API");
            eprintln!("      reference and ABL Reference bundles)");
            eprintln!("      Options: --bundle <id[,id...]> --refresh --catalog-only --limit <n>");
            eprintln!("                --names <a,b,c> --no-member-details --out <path>");
            eprintln!("  builtin-catalog <dump> - Write resources/progress_builtin_reflected.json");
            eprintln!("      from a reflection dump (docs/design/builtin-catalog.md)");
            eprintln!("      Options: --out <path> --crawl <path> --source <name>");
            eprintln!("  builtin-reflect - Run the reflection program on an OpenEdge installation");
            eprintln!(
                "      (DLC, or OXABL_OPENEDGE_EXEC with OXABL_OPENEDGE_SCRATCH) and write the"
            );
            eprintln!("      catalog from its dump (docs/design/builtin-catalog.md)");
            eprintln!("      Options: --dump <file> --dump-only --out <path>");
            eprintln!("  handles  - Crawl the handle pages of the ABL Reference and write");
            eprintln!("      resources/progress_handles.json");
            eprintln!("      Options: --refresh --limit <n> --out <path>");
            std::process::exit(1);
        }
    }
}
