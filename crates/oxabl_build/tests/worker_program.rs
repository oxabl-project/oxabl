//! The parts of the worker program: what the compile key hashes, and what it
//! leaves out.

use oxabl_build::worker::program::{
    COMPILE_PART, DRIVER_PART, SCHEMA_PART, STARTUP_PART, VIEW_PART, compile_digest, hash,
    key_digest, key_digest_of, source,
};
use oxabl_lexer::{Kind, tokenize};

/// The BLAKE3 hash of the compile part. An edit of
/// `resources/oxabl_worker_compile.p` changes it, and with it every compile
/// key of every user: change this value in the same diff on purpose, and say
/// so in the release notes. The alias in `program.rs` stops applying then.
const COMPILE_PART_DIGEST: &str =
    "aaff9bcafe00f377f5b7610f549adfe348fac37d1cf6b0eec1009ce10e49c999";

/// The BLAKE3 hash of the whole worker program of release 5.3.2, which that
/// release put in the worker section of every compile key.
const RELEASED_PROGRAM_DIGEST: &str =
    "cdd13b1ffca241532b7ab473551f2f6d3b31a9680baf30b7dbd363603bc9f019";

#[test]
fn the_compile_part_is_the_one_the_digest_pins() {
    assert_eq!(
        compile_digest().to_hex().as_str(),
        COMPILE_PART_DIGEST,
        "the compile part changed: every compile key moves with it"
    );
}

#[test]
fn the_key_keeps_the_released_digest_for_exactly_the_pinned_compile_part() {
    assert_eq!(key_digest().to_hex().as_str(), RELEASED_PROGRAM_DIGEST);
    let pinned = blake3::Hash::from_hex(COMPILE_PART_DIGEST).unwrap();
    assert_eq!(
        key_digest_of(pinned).to_hex().as_str(),
        RELEASED_PROGRAM_DIGEST
    );
}

#[test]
fn any_other_compile_part_stands_for_itself_in_the_key() {
    for edited in [
        format!("{COMPILE_PART} "),
        COMPILE_PART.replacen("TRUE", "FALSE", 1),
        String::new(),
    ] {
        let digest = blake3::hash(edited.as_bytes());
        assert_ne!(digest, compile_digest());
        assert_eq!(key_digest_of(digest), digest, "an edited compile part");
    }
    let released = blake3::Hash::from_hex(RELEASED_PROGRAM_DIGEST).unwrap();
    assert_eq!(
        key_digest_of(released),
        released,
        "the alias is not a chain"
    );
}

#[test]
fn the_program_is_the_header_and_the_five_parts_in_order() {
    let text = source();
    assert!(text.starts_with("/* oxabl-worker protocol 1 */\n"));
    assert_eq!(
        text,
        format!(
            "/* oxabl-worker protocol 1 */\n{COMPILE_PART}{VIEW_PART}{STARTUP_PART}{SCHEMA_PART}{DRIVER_PART}"
        )
    );
    assert_eq!(hash(), blake3::hash(text.as_bytes()));
    assert_ne!(
        hash(),
        compile_digest(),
        "the program hash and the compile hash name different texts"
    );
}

/// A statement of the driver part that can change how a unit compiles. Each
/// rule has the snippets that must trip it, so the deny list proves itself.
struct Rule {
    name: &'static str,
    matches: fn(&[Token]) -> bool,
    snippets: &'static [&'static str],
}

struct Token {
    kind: Kind,
    text: String,
}

fn is(window: &[Token], at: usize, kind: Kind) -> bool {
    window.get(at).is_some_and(|token| token.kind == kind)
}

fn named(window: &[Token], at: usize, name: &str) -> bool {
    window.get(at).is_some_and(|token| token.text == name)
}

const DENY: &[Rule] = &[
    Rule {
        name: "COMPILE",
        matches: |w| is(w, 0, Kind::Compile),
        snippets: &["COMPILE x.p SAVE.", "compi x.p SAVE."],
    },
    Rule {
        name: "assignment to PROPATH",
        matches: |w| is(w, 0, Kind::Propath) && is(w, 1, Kind::Equals),
        snippets: &["PROPATH = \"x\".", "ASSIGN PROPATH = \"x\"."],
    },
    Rule {
        name: "assignment to a SESSION or COMPILER attribute",
        matches: |w| {
            (is(w, 0, Kind::Session) || is(w, 0, Kind::Compiler))
                && is(w, 1, Kind::Colon)
                && is(w, 3, Kind::Equals)
        },
        snippets: &[
            "SESSION:DATE-FORMAT = \"ymd\".",
            "COMPILER:MULTI-COMPILE = FALSE.",
            "ASSIGN SESSION:YEAR-OFFSET = 1900.",
        ],
    },
    Rule {
        name: "CREATE ALIAS or DELETE ALIAS",
        matches: |w| (is(w, 0, Kind::Create) || is(w, 0, Kind::Delete)) && is(w, 1, Kind::Alias),
        snippets: &["CREATE ALIAS a FOR DATABASE b.", "DELETE ALIAS a."],
    },
    Rule {
        name: "CONNECT or DISCONNECT",
        matches: |w| is(w, 0, Kind::Connect) || is(w, 0, Kind::Disconnect),
        snippets: &["CONNECT -db x.", "DISCONNECT x."],
    },
    Rule {
        name: "RUN VALUE",
        matches: |w| is(w, 0, Kind::Run) && is(w, 1, Kind::Value),
        snippets: &["RUN VALUE(\"x.p\")."],
    },
    Rule {
        name: "OS-COMMAND",
        matches: |w| is(w, 0, Kind::OsCommand),
        snippets: &["OS-COMMAND SILENT \"x\"."],
    },
    Rule {
        name: "a preprocessor definition",
        matches: |w| is(w, 0, Kind::PreprocGlobalDefine) || is(w, 0, Kind::PreprocScopedDefine),
        snippets: &["&GLOBAL-DEFINE x 1", "&SCOPED-DEFINE x 1"],
    },
    Rule {
        name: "a super or persistent procedure",
        matches: |w| {
            named(w, 0, "add-super-procedure")
                || named(w, 0, "remove-super-procedure")
                || is(w, 0, Kind::Persistent)
        },
        snippets: &[
            "THIS-PROCEDURE:ADD-SUPER-PROCEDURE(h).",
            "SESSION:ADD-SUPER-PROCEDURE(h).",
            "SESSION:REMOVE-SUPER-PROCEDURE(h).",
            "RUN x.p PERSISTENT SET h.",
        ],
    },
];

fn code_tokens(text: &str) -> Vec<Token> {
    tokenize(text)
        .into_iter()
        .filter(|token| token.kind != Kind::Comment)
        .map(|token| Token {
            kind: token.kind,
            text: token.slice(text).to_ascii_lowercase(),
        })
        .collect()
}

/// The names of the rules that the text trips.
fn violations(text: &str) -> Vec<&'static str> {
    let tokens = code_tokens(text);
    let mut found = Vec::new();
    for at in 0..tokens.len() {
        for rule in DENY {
            if (rule.matches)(&tokens[at..]) && !found.contains(&rule.name) {
                found.push(rule.name);
            }
        }
    }
    found
}

#[test]
fn the_driver_part_holds_no_statement_that_can_change_a_compile() {
    assert_eq!(violations(DRIVER_PART), Vec::<&str>::new());
}

#[test]
fn each_rule_of_the_lint_trips_on_its_snippets() {
    for rule in DENY {
        assert!(!rule.snippets.is_empty(), "{} has no snippet", rule.name);
        for snippet in rule.snippets {
            let driver = format!("{DRIVER_PART}\n{snippet}\n");
            assert_eq!(
                violations(&driver),
                [rule.name],
                "the driver with `{snippet}` must trip exactly `{}`",
                rule.name
            );
        }
    }
}

#[test]
fn a_snippet_in_a_comment_or_a_string_is_not_a_statement() {
    let driver =
        format!("{DRIVER_PART}\n/* COMPILE x. PROPATH = \"a\". */\nDISPLAY \"COMPILE\".\n");
    assert_eq!(violations(&driver), Vec::<&str>::new());
}

#[test]
fn the_lint_sees_the_statements_that_make_the_compile_part_the_compile() {
    let found = violations(COMPILE_PART);
    for rule in [
        "RUN VALUE",
        "assignment to PROPATH",
        "assignment to a SESSION or COMPILER attribute",
    ] {
        assert!(found.contains(&rule), "{rule} is not in {found:?}");
    }
}

/// The statement text that the view part writes into its compile procedure
/// holds no phrase that makes r-code, and the part has none of its own.
#[test]
fn the_view_part_makes_no_rcode() {
    let upper = VIEW_PART.to_ascii_uppercase();
    for phrase in ["SAVE", "GENERATE-MD5", "MIN-SIZE"] {
        assert!(!upper.contains(phrase), "the view part names {phrase}");
    }
    assert!(
        upper.contains("COMPILE VALUE(PCNAME)"),
        "the view part holds the compile statement the test guards"
    );
}

/// A bare `COMPILE` without `SAVE` is not a syntax check: OpenEdge aborts it
/// with error 468 when the r-code of the source exists, as it does after a
/// build with `[build].rcode = "beside-source"`. The syntax shape must
/// compile with an output phrase that writes no r-code, and `LISTING` runs
/// the full compiler.
#[test]
fn the_syntax_shape_compiles_with_a_listing_and_no_save() {
    let upper = VIEW_PART.to_ascii_uppercase();
    let syntax = upper
        .find("WHEN \"SYNTAX\"")
        .expect("the view part has a syntax shape");
    let branch = &upper[syntax..];
    let end = branch.find("END CASE").expect("the CASE ends");
    let branch = &branch[..end];
    assert!(
        branch.contains("LISTING VALUE(PCOUT)"),
        "the syntax shape compiles with LISTING: {branch}"
    );
    assert!(
        !branch.contains("SAVE"),
        "the syntax shape names no SAVE: {branch}"
    );
}

/// The one `RUN VALUE` of the view part: it runs the procedure that the view
/// writes. Every build worker loads the view part, so no other statement
/// that can change a compile may sit in it.
const ALLOWED_RUN: &str = "RUN VALUE(gcCwd + \"/\" + cGen)";

/// The first word of each statement of `text` outside a `PROCEDURE` or
/// `FUNCTION`, other than `DEFINE`. Such a statement runs when a worker loads
/// the program.
fn top_level_statements(text: &str) -> Vec<String> {
    let tokens: Vec<Token> = tokenize(text)
        .into_iter()
        .filter(|token| !matches!(token.kind, Kind::Comment | Kind::Eof))
        .map(|token| Token {
            kind: token.kind,
            text: token.slice(text).to_ascii_lowercase(),
        })
        .collect();
    let mut found = Vec::new();
    let (mut at, mut start) = (0, true);
    while at < tokens.len() {
        let token = &tokens[at];
        match (start, token.kind) {
            (true, Kind::Procedure | Kind::Function) => {
                while at < tokens.len()
                    && !(tokens[at].kind == Kind::End
                        && tokens.get(at + 1).is_some_and(|next| {
                            matches!(next.kind, Kind::Procedure | Kind::Function)
                        }))
                {
                    at += 1;
                }
                at += 1;
                start = false;
            }
            (true, Kind::Define) => start = false,
            (true, _) => {
                found.push(token.text.clone());
                start = false;
            }
            (false, Kind::Period) => start = true,
            (false, _) => {}
        }
        at += 1;
    }
    found
}

#[test]
fn the_view_part_holds_no_statement_that_can_change_a_compile() {
    assert_eq!(
        VIEW_PART.matches(ALLOWED_RUN).count(),
        1,
        "the view part runs its procedure with exactly one RUN VALUE"
    );
    let without = VIEW_PART.replace(ALLOWED_RUN, "RUN viewer");
    assert_eq!(violations(&without), Vec::<&str>::new());
    assert_eq!(top_level_statements(VIEW_PART), Vec::<String>::new());
}

#[test]
fn each_rule_trips_on_a_statement_added_to_the_view_part() {
    for rule in DENY {
        for snippet in rule.snippets {
            let part = VIEW_PART.replace(ALLOWED_RUN, "RUN viewer");
            let part = format!("{part}\nPROCEDURE other:\n    {snippet}\nEND PROCEDURE.\n");
            assert!(
                violations(&part).contains(&rule.name),
                "`{snippet}` in a procedure of the view part must trip `{}`",
                rule.name
            );
        }
    }
    let second = format!("{VIEW_PART}\nPROCEDURE other:\n    {ALLOWED_RUN}.\nEND PROCEDURE.\n");
    assert_eq!(
        second.matches(ALLOWED_RUN).count(),
        2,
        "a second RUN VALUE is not the allowed one"
    );
}

#[test]
fn a_statement_outside_a_procedure_of_the_view_part_is_found() {
    for snippet in [
        "PROPATH = \"x\".",
        "SESSION:DATE-FORMAT = \"ymd\".",
        "RUN \"other.p\".",
        "DISPLAY \"x\".",
        "ASSIGN gcName = \"x\".",
    ] {
        let part = format!("{VIEW_PART}\n{snippet}\n");
        assert_eq!(
            top_level_statements(&part).len(),
            1,
            "`{snippet}` at the top level of the view part"
        );
    }
    let inside = format!("{VIEW_PART}\nPROCEDURE other:\n    DISPLAY \"x\".\nEND PROCEDURE.\n");
    assert_eq!(top_level_statements(&inside), Vec::<String>::new());
}

/// The one `RUN VALUE` of the startup part: it runs the project's startup
/// program. The compile key does not hash the part, so no other statement
/// that can change a compile may sit in it: the program's own effects reach
/// the key through the environment identity.
const STARTUP_RUN: &str = "RUN VALUE(pcPrivate) NO-ERROR";

#[test]
fn the_startup_part_runs_the_startup_program_with_exactly_one_run_value() {
    assert_eq!(STARTUP_PART.matches(STARTUP_RUN).count(), 1);
    let without = STARTUP_PART.replace(STARTUP_RUN, "RUN other");
    assert_eq!(violations(&without), Vec::<&str>::new());
    assert_eq!(top_level_statements(STARTUP_PART), Vec::<String>::new());
}

#[test]
fn each_rule_trips_on_a_statement_added_to_the_startup_part() {
    for rule in DENY {
        for snippet in rule.snippets {
            let part = STARTUP_PART.replace(STARTUP_RUN, "RUN other");
            let part = format!("{part}\nPROCEDURE other:\n    {snippet}\nEND PROCEDURE.\n");
            assert!(
                violations(&part).contains(&rule.name),
                "`{snippet}` in a procedure of the startup part must trip `{}`",
                rule.name
            );
        }
    }
}

const ALIAS_RULE: &str = "CREATE ALIAS or DELETE ALIAS";

/// The alias statements that the schema part may hold: it makes `DICTDB` for
/// the database that a variable names, and removes `DICTDB`. `CREATE` may end
/// in `NO-ERROR`; `DELETE ALIAS` has no such option, and OpenEdge does not
/// compile it. Any other alias statement is a violation.
fn alias_statement_is_allowed(window: &[Token]) -> bool {
    let words = |from: usize, expected: &[&str]| {
        expected
            .iter()
            .enumerate()
            .all(|(at, word)| named(window, from + at, word))
    };
    let ends = |at: usize| {
        is(window, at, Kind::Period)
            || (is(window, at, Kind::NoError) && is(window, at + 1, Kind::Period))
    };
    match window.first().map(|token| token.kind) {
        Some(Kind::Create) => {
            words(2, &["dictdb", "for", "database", "value", "("])
                && is(window, 7, Kind::Identifier)
                && is(window, 8, Kind::RightParen)
                && ends(9)
        }
        Some(Kind::Delete) => words(2, &["dictdb"]) && is(window, 3, Kind::Period),
        _ => false,
    }
}

/// The programs that the schema part may run by name: the two of the
/// Dictionary. Every other `RUN` names a procedure of the program, which has
/// no `/` or `.` in its name.
const ALLOWED_PROGRAMS: [&str; 2] = ["prodict/dump_df.p", "prodict/load_df.p"];

/// The names that the schema part's `RUN` statements run, as written: the text
/// after `RUN` up to its `(`, `NO-ERROR` or the end of the line.
fn run_targets(text: &str) -> Vec<String> {
    tokenize(text)
        .into_iter()
        .filter(|token| token.kind == Kind::Run)
        .map(|run| {
            let rest = &text[run.end as usize..];
            let line = rest.lines().next().unwrap_or_default();
            let line = line.split('(').next().unwrap_or_default();
            let upper = line.to_ascii_uppercase();
            let line = &line[..upper.find("NO-ERROR").unwrap_or(line.len())];
            line.trim()
                .trim_end_matches('.')
                .trim()
                .to_ascii_lowercase()
        })
        .collect()
}

/// The names of the rules that the schema part trips: every rule of the
/// driver's list, except the two alias statements it is for, and a `RUN` of
/// any program but the two of the Dictionary.
fn schema_violations(text: &str) -> Vec<String> {
    let mut found: Vec<String> = violations(text)
        .into_iter()
        .filter(|name| *name != ALIAS_RULE)
        .map(String::from)
        .collect();
    let tokens = code_tokens(text);
    let refused_alias = (0..tokens.len()).any(|at| {
        matches!(tokens[at].kind, Kind::Create | Kind::Delete)
            && is(&tokens[at..], 1, Kind::Alias)
            && !alias_statement_is_allowed(&tokens[at..])
    });
    if refused_alias {
        found.push(format!("{ALIAS_RULE} outside its allowed form"));
    }
    let targets = run_targets(text);
    if targets
        .iter()
        .any(|target| target.contains(['/', '.']) && !ALLOWED_PROGRAMS.contains(&target.as_str()))
    {
        found.push("RUN of a program other than the two of the Dictionary".to_string());
    }
    // A `RUN name` of a name that no procedure of the program has would run
    // the file `name.r` or `name.p` of the PROPATH.
    let procedures = procedure_names(&code_tokens(source()));
    if targets.iter().any(|target| {
        !target.contains(['/', '.'])
            && target != "value"
            && !target.is_empty()
            && !procedures.contains(target)
    }) {
        found.push("RUN of a name that is no procedure of the program".to_string());
    }
    if tokens.iter().any(|token| token.text == "through") {
        found.push("INPUT THROUGH or OUTPUT THROUGH".to_string());
    }
    let refused_delete = (0..tokens.len())
        .any(|at| is(&tokens[at..], 0, Kind::OsDelete) && !os_delete_is_allowed(&tokens[at..]));
    if refused_delete {
        found.push("OS-DELETE of anything but VALUE(variable)".to_string());
    }
    found
}

/// The names of the procedures that the tokens define, lower case.
fn procedure_names(tokens: &[Token]) -> Vec<String> {
    (0..tokens.len().saturating_sub(1))
        .filter(|&at| is(tokens, at, Kind::Procedure))
        .map(|at| tokens[at + 1].text.clone())
        .collect()
}

/// `OS-DELETE VALUE(variable).`: the one deletion of the schema part, of the
/// error file that its own load wrote.
fn os_delete_is_allowed(window: &[Token]) -> bool {
    is(window, 1, Kind::Value)
        && is(window, 2, Kind::LeftParen)
        && is(window, 3, Kind::Identifier)
        && is(window, 4, Kind::RightParen)
        && is(window, 5, Kind::Period)
}

#[test]
fn the_schema_part_holds_only_its_four_statements() {
    assert_eq!(schema_violations(SCHEMA_PART), Vec::<String>::new());
    assert_eq!(top_level_statements(SCHEMA_PART), Vec::<String>::new());
    let targets = run_targets(SCHEMA_PART);
    for program in ALLOWED_PROGRAMS {
        assert!(
            targets.iter().any(|target| target == program),
            "the schema part runs {program}: {targets:?}"
        );
    }
    assert!(
        SCHEMA_PART.contains("CREATE ALIAS DICTDB FOR DATABASE VALUE(")
            && SCHEMA_PART.contains("DELETE ALIAS DICTDB"),
        "the schema part makes and removes the alias the lint allows"
    );
}

#[test]
fn the_schema_part_lint_refuses_everything_else() {
    let cases: [(&str, &str); 14] = [
        ("RUN VALUE(\"x.p\").", "RUN VALUE"),
        ("OS-COMMAND SILENT \"x\".", "OS-COMMAND"),
        ("CONNECT -db x.", "CONNECT or DISCONNECT"),
        ("DISCONNECT x.", "CONNECT or DISCONNECT"),
        (
            "CREATE ALIAS other FOR DATABASE VALUE(pcLdb).",
            "CREATE ALIAS or DELETE ALIAS outside its allowed form",
        ),
        (
            "CREATE ALIAS DICTDB FOR DATABASE \"ledger\".",
            "CREATE ALIAS or DELETE ALIAS outside its allowed form",
        ),
        (
            "DELETE ALIAS other.",
            "CREATE ALIAS or DELETE ALIAS outside its allowed form",
        ),
        (
            "DELETE ALIAS DICTDB NO-ERROR.",
            "CREATE ALIAS or DELETE ALIAS outside its allowed form",
        ),
        (
            "RUN other/program.p.",
            "RUN of a program other than the two of the Dictionary",
        ),
        ("COMPILE x.p SAVE.", "COMPILE"),
        (
            "OS-DELETE VALUE(\"/home/x\") RECURSIVE.",
            "OS-DELETE of anything but VALUE(variable)",
        ),
        (
            "INPUT THROUGH VALUE(cCommand).",
            "INPUT THROUGH or OUTPUT THROUGH",
        ),
        (
            "OUTPUT THROUGH VALUE(cCommand).",
            "INPUT THROUGH or OUTPUT THROUGH",
        ),
        (
            "RUN nosuchprocedure.",
            "RUN of a name that is no procedure of the program",
        ),
    ];
    for (snippet, rule) in cases {
        let part = format!("{SCHEMA_PART}\nPROCEDURE other:\n    {snippet}\nEND PROCEDURE.\n");
        assert_eq!(
            schema_violations(&part),
            [rule],
            "`{snippet}` in a procedure of the schema part"
        );
    }
    for allowed in [
        "CREATE ALIAS DICTDB FOR DATABASE VALUE(cOther) NO-ERROR.",
        "DELETE ALIAS DICTDB.",
        "RUN prodict/load_df.p (pcFile) NO-ERROR.",
        "RUN dumpDf(a, b, OUTPUT c, OUTPUT d).",
        "OS-DELETE VALUE(cHere).",
    ] {
        let part = format!("{SCHEMA_PART}\nPROCEDURE other:\n    {allowed}\nEND PROCEDURE.\n");
        assert_eq!(
            schema_violations(&part),
            Vec::<String>::new(),
            "`{allowed}` is one of the allowed statements"
        );
    }
}

#[test]
fn a_statement_outside_a_procedure_of_the_schema_part_is_found() {
    for snippet in ["PROPATH = \"x\".", "RUN \"other.p\".", "DISPLAY \"x\"."] {
        let part = format!("{SCHEMA_PART}\n{snippet}\n");
        assert_eq!(
            top_level_statements(&part).len(),
            1,
            "`{snippet}` at the top level of the schema part"
        );
    }
}

#[test]
fn the_schema_part_changes_the_program_hash_and_not_the_key_digest() {
    assert_ne!(
        hash(),
        blake3::hash(format!("{COMPILE_PART}{VIEW_PART}{STARTUP_PART}{DRIVER_PART}").as_bytes())
    );
    assert_eq!(key_digest().to_hex().as_str(), RELEASED_PROGRAM_DIGEST);
}

#[test]
fn the_startup_part_changes_the_program_hash_and_not_the_key_digest() {
    assert_ne!(
        hash(),
        blake3::hash(format!("{COMPILE_PART}{VIEW_PART}{DRIVER_PART}").as_bytes())
    );
    assert_eq!(key_digest().to_hex().as_str(), RELEASED_PROGRAM_DIGEST);
}
