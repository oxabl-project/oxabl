//! The static call graph.
//!
//! [`FileCalls::extract`] lists the calls one parsed file makes and what each
//! one calls, as far as the file shows it: a `RUN` of an internal procedure,
//! of another program, of an internal procedure of a program the file runs
//! persistently (`RUN p IN h`), and calls of the file's own user-defined
//! functions. What the file cannot tell is [`CallTarget::Unknown`] with a
//! reason, never a guess: `RUN VALUE(...)`, a handle the file does not set
//! with `RUN ... PERSISTENT SET`, a super procedure, `DYNAMIC-FUNCTION`,
//! `PUBLISH`, and a method call on an object or handle.
//!
//! [`resolve_program`] turns a program name into a file over the search path
//! through the run index ([`WorkspaceIndex::program`]), and [`CallGraph`] holds
//! the resolved edges between routines of many files, with their strongly
//! connected components for a fixed point over the graph.
//!
//! The semantics, with confidence marks, are in
//! `docs/design/strict-analysis-open-questions.md`, section 8.

use std::path::Path;

use oxabl_ast::{
    AstPools, CreateTarget, DataType, ExprId, Expression, ExpressionKind, Literal, OnAction,
    OnKind, ParameterDirection, ParameterType, PersistentRunTarget, RunTarget, Span, Statement,
    StatementKind, StmtList, TypeSource, WidgetTrigger,
};
use oxabl_common::CaselessName;
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::{IndexAnswer, IndexName, IndexedFileId, WorkspaceIndex};
use rustc_hash::{FxHashMap, FxHashSet};

/// Call sites past this many in one file are dropped, and the file is marked
/// [`FileCalls::truncated`].
pub const MAX_SITES: usize = 20_000;

/// Edges past this many in one [`CallGraph`] are dropped, and the graph is
/// marked [`CallGraph::truncated`].
pub const MAX_EDGES: usize = 2_000_000;

/// Why a call's target is not known.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum UnknownCall {
    /// `RUN VALUE(...)`, `DYNAMIC-FUNCTION`, `DYNAMIC-INVOKE`, `DYNAMIC-NEW`.
    Dynamic,
    /// `RUN p IN h` (or a function declared `IN h`) where the file does not
    /// set `h` only with `RUN ... PERSISTENT SET h` of one program.
    Handle,
    /// `RUN SUPER`, `SUPER(...)` in a function, or a routine declared
    /// `IN SUPER`: the super procedures are added at run time.
    Super,
    /// `PUBLISH`: the subscribers are known at run time.
    Event,
    /// A method call on an object or a handle.
    Method,
    /// The target is spelled with text the preprocessor did not expand.
    Unexpanded,
    /// No file on the search path supplies the program.
    NotFound,
    /// A file supplies the program but cannot be used (unreadable, its parse
    /// recovered, or it is the file being analysed).
    Unusable,
    /// Several files match the program name.
    Ambiguous,
    /// The program was found, but not the internal procedure the call names.
    NoRoutine,
}

impl UnknownCall {
    /// Kebab-case name used in dumps and reports.
    pub fn as_str(self) -> &'static str {
        match self {
            UnknownCall::Dynamic => "dynamic",
            UnknownCall::Handle => "handle",
            UnknownCall::Super => "super",
            UnknownCall::Event => "event",
            UnknownCall::Method => "method",
            UnknownCall::Unexpanded => "unexpanded",
            UnknownCall::NotFound => "not-found",
            UnknownCall::Unusable => "unusable",
            UnknownCall::Ambiguous => "ambiguous",
            UnknownCall::NoRoutine => "no-routine",
        }
    }
}

/// What a call site calls.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum CallTarget {
    /// An internal procedure of the file, with a body (also `RUN p IN
    /// THIS-PROCEDURE`).
    Procedure(String),
    /// A user-defined function of the file, with a body.
    Function(String),
    /// A method of the class the file defines, called on `THIS-OBJECT` or
    /// without a receiver.
    Method(String),
    /// Another program, by the name written (`RUN x.p`, `RUN dir/x`).
    Program(String),
    /// An internal procedure of another program: `RUN procedure IN h`, where
    /// every `PERSISTENT SET h` of the file runs `program`.
    InProgram { program: String, procedure: String },
    /// An entry point of a shared library (`PROCEDURE p EXTERNAL "lib"`): no
    /// database effects.
    Library(String),
    /// Not known.
    Unknown {
        /// The name written, when there is one.
        name: Option<String>,
        reason: UnknownCall,
    },
}

/// How a call runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CallKind {
    /// `RUN`.
    Run,
    /// `RUN ... PERSISTENT`: the program's main block runs now, and its
    /// internal procedures stay callable.
    Persistent,
    /// `RUN ... ASYNCHRONOUS` or `RUN ... ON SERVER h`: another session runs
    /// the callee, outside the caller's transaction.
    Remote,
    /// A function or method call in an expression.
    Call,
    /// `PUBLISH`.
    Publish,
}

/// One call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallSite {
    /// The `RUN` or `PUBLISH` statement, or the name of the called function
    /// or method.
    pub at: Span,
    pub kind: CallKind,
    pub target: CallTarget,
}

// The size of a call site is locked: the index keeps one for each call of each
// file. The check runs on 64-bit targets only. Raise the bound only on purpose.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<CallSite>() <= 64);

/// The calls of one file, and the routines they may name.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FileCalls {
    /// Every call, in source order.
    pub sites: Vec<CallSite>,
    /// Internal procedures with a body, as written.
    pub procedures: Vec<String>,
    /// User-defined functions with a body, as written.
    pub functions: Vec<String>,
    /// More than [`MAX_SITES`] calls: the rest are not listed.
    pub truncated: bool,
    /// The calls whose target is computed, from all the calls of the file,
    /// also past [`MAX_SITES`].
    pub dynamic: DynamicCalls,
    /// Where the file sets a fact of `dynamic` that the rename of a routine
    /// cannot follow, in source order, at most [`MAX_SITES`]. The rules of
    /// `strict.calls` and `rename` report these.
    pub blockers: Vec<Blocker>,
}

/// What the rename of a routine cannot follow, and the places.
#[derive(Default)]
struct Facts {
    dynamic: DynamicCalls,
    blockers: Vec<Blocker>,
}

/// A place that can call a routine by a name that the search for the routine
/// does not follow.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Blocker {
    pub at: Span,
    pub cause: Cause,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Cause {
    /// `RUN VALUE` or `PERSISTENT RUN VALUE`; `literal` when the expression is
    /// one string.
    RunValue { literal: bool },
    /// `CREATE CALL`.
    CreateCall,
    /// `DYNAMIC-FUNCTION`.
    DynamicFunction,
    /// An event statement or a callback that names its routine by an
    /// expression, with the word of the statement or the method.
    ComputedName(&'static str),
    /// A call of this routine through a handle that is not followed, or of a
    /// routine that a super procedure supplies.
    Unfollowed(String),
    /// `RUN SUPER` or `SUPER(...)` outside a class: any routine.
    Super,
    /// The file makes more than [`MAX_SITES`] calls: any routine.
    TooManyCalls,
    /// `ADD-SUPER-PROCEDURE`.
    AddSuperProcedure,
}

/// A call whose target the text does not write as a name, so a rename cannot
/// edit it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ComputedCall {
    pub at: Span,
    pub form: ComputedForm,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ComputedForm {
    /// `RUN VALUE(...)`.
    RunValue,
    /// `CREATE CALL`.
    CreateCall,
    /// `DYNAMIC-FUNCTION`.
    DynamicFunction,
    /// `DYNAMIC-INVOKE` or `DYNAMIC-PROPERTY`: `object` when the first argument
    /// is not one string, `name` when the second is not.
    Member {
        word: &'static str,
        object: bool,
        name: bool,
    },
    /// `DYNAMIC-NEW`.
    DynamicNew,
    /// `GetClass`.
    GetClass,
    /// A reflection method that reaches a member, or lists the members.
    Reflection,
    /// The string form of a class event's `Subscribe` or `Unsubscribe`.
    Subscribe,
    /// An event statement or a callback, with its word.
    Event(&'static str),
}

impl ComputedForm {
    /// The word of the call.
    pub fn word(self) -> &'static str {
        match self {
            ComputedForm::RunValue => "RUN VALUE",
            ComputedForm::CreateCall => "CREATE CALL",
            ComputedForm::DynamicFunction => "DYNAMIC-FUNCTION",
            ComputedForm::Member { word, .. } | ComputedForm::Event(word) => word,
            ComputedForm::DynamicNew => "DYNAMIC-NEW",
            ComputedForm::GetClass => "GetClass",
            ComputedForm::Reflection => "a reflection method",
            ComputedForm::Subscribe => "Subscribe",
        }
    }
}

/// Each call of `source` that takes a computed name, in source order.
pub fn computed_calls(source: &str) -> Vec<ComputedCall> {
    let code: Vec<Token> = oxabl_lexer::tokenize(source)
        .into_iter()
        .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
        .collect();
    let refs: Vec<&Token> = code.iter().collect();
    let mut facts = Facts::default();
    note_event_names(source, &code, &mut facts);
    note_name_facts(source, &code, &mut facts);
    let mut found: Vec<ComputedCall> = facts
        .blockers
        .iter()
        .filter_map(|blocker| match blocker.cause {
            Cause::ComputedName(word) => Some(ComputedCall {
                at: blocker.at,
                form: ComputedForm::Event(word),
            }),
            _ => None,
        })
        .collect();
    for (at, token) in code.iter().enumerate() {
        if let Some(form) = computed_form(source, &code, &refs, at) {
            found.push(ComputedCall {
                at: Span {
                    start: token.start,
                    end: token.end,
                },
                form,
            });
        }
    }
    found.sort_by_key(|call| call.at.start);
    found
}

/// The computed call that begins at token `at` of `code`, which holds no
/// comment. `refs` are the same tokens.
fn computed_form(source: &str, code: &[Token], refs: &[&Token], at: usize) -> Option<ComputedForm> {
    let token = &code[at];
    if token.kind == Kind::StringLiteral {
        return None;
    }
    let word = text(source, token);
    let next = code.get(at + 1);
    let kind = next.map(|t| t.kind);
    let opens = kind == Some(Kind::LeftParen);
    let string = |open, index| argument_is_string(code, open, index);
    match token.kind {
        Kind::Run => {
            let value = next.is_some_and(|t| same(text(source, t), "value"));
            (value && !string(at + 2, 0)).then_some(ComputedForm::RunValue)
        }
        Kind::Create => (kind == Some(Kind::Call)).then_some(ComputedForm::CreateCall),
        Kind::DynamicFunction => (opens && !names_one_string(source, refs.get(at + 2..)?))
            .then_some(ComputedForm::DynamicFunction),
        // `DYNAMIC-NEW name (arguments)`: the name is all up to the `(`.
        Kind::DynamicNew => {
            let literal = kind == Some(Kind::StringLiteral)
                && code.get(at + 2).is_some_and(|t| t.kind == Kind::LeftParen);
            (!literal).then_some(ComputedForm::DynamicNew)
        }
        _ if opens && (token.kind == Kind::DynamicInvoke || is_dynamic_property(word)) => {
            let (object, name) = (!string(at + 1, 0), !string(at + 1, 1));
            let word = if token.kind == Kind::DynamicInvoke {
                "DYNAMIC-INVOKE"
            } else {
                "DYNAMIC-PROPERTY"
            };
            (object || name).then_some(ComputedForm::Member { word, object, name })
        }
        _ if opens && after_attribute_colon(code, at) => {
            let empty = code.get(at + 2).is_some_and(|t| t.kind == Kind::RightParen);
            if same(word, "GetClass") {
                (!empty && !string(at + 1, 0)).then_some(ComputedForm::GetClass)
            } else if is_member_reflection(word) {
                (!string(at + 1, 0)).then_some(ComputedForm::Reflection)
            } else if same(word, "Subscribe") || same(word, "Unsubscribe") {
                let mut calls = DynamicCalls::default();
                note_subscribe(source, refs, at + 2, &mut calls);
                calls.subscribed_computed.then_some(ComputedForm::Subscribe)
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Whether `word` is `DYNAMIC-PROPERTY` or an abbreviation of it.
fn is_dynamic_property(word: &str) -> bool {
    const FULL: &str = "dynamic-property";
    ("dynamic-prop".len()..=FULL.len()).contains(&word.len())
        && FULL[..word.len()].eq_ignore_ascii_case(word)
}

/// The kinds of call that a file makes and that no static search can follow to
/// a program, a class or a member. A workspace pass joins the facts of its
/// files ([`absorb`](Self::absorb)).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct DynamicCalls {
    /// `RUN VALUE(...)`, `ON ... PERSISTENT RUN VALUE(...)` and `CREATE CALL`:
    /// any program.
    pub run_value: bool,
    /// `DYNAMIC-NEW`: any class.
    pub dynamic_new: bool,
    /// `DYNAMIC-INVOKE`, and `CREATE CALL`: any method, also a static one by
    /// class name.
    pub dynamic_invoke: bool,
    /// `DYNAMIC-PROPERTY`: any property.
    pub dynamic_property: bool,
    /// A `Progress.Lang.Class` reflection call (`GetClass`, `GetConstructor`,
    /// or any call of [`member_reflection`](Self::member_reflection)): a class
    /// by a name that the call computes.
    pub reflection: bool,
    /// A reflection call that reaches a member by a name that the call
    /// computes, or every member of a class (`GetMethod`, `GetMethods`,
    /// `GetProperty`, `GetProperties`, `GetEvent`, `GetEvents`, `GetVariable`,
    /// `GetVariables`, `Invoke`, `GetPropertyValue`, `SetPropertyValue`).
    /// `GetClass` alone reaches no member: a member of the class it gives is
    /// reached through one of these, or through `DYNAMIC-INVOKE`.
    pub member_reflection: bool,
    /// The folded method names that the string form of a class event's
    /// `Subscribe` or `Unsubscribe` names (`Subscribe(THIS-OBJECT, "Name")`).
    pub subscribed: std::collections::BTreeSet<String>,
    /// That form with a name that is computed: any method.
    pub subscribed_computed: bool,
    /// `DYNAMIC-FUNCTION`: any user-defined function, by a name that the call
    /// computes or writes in a string.
    pub dynamic_function: bool,
    /// A `DYNAMIC-FUNCTION` whose name is not one string. A name in one string
    /// is in [`name_strings`](Self::name_strings).
    pub dynamic_function_computed: bool,
    /// The folded names of the routines that a call names through a handle
    /// that the file does not follow or a super procedure (`RUN p IN
    /// hParameter`).
    pub unfollowed: std::collections::BTreeSet<String>,
    /// A call of that kind with no name (`RUN SUPER`), or a list of calls cut
    /// at [`MAX_SITES`]: any routine can be called.
    pub unfollowed_any: bool,
    /// The `RUN`s whose routine a super procedure can supply, as folded name
    /// and program. A `RUN` with no handle of a name that the file does not
    /// declare has an empty program: the name is a program, or a routine that a
    /// super procedure supplies. A `RUN p IN h` whose handle is followed has
    /// the program of the handle.
    pub plain_runs: std::collections::BTreeSet<(String, String)>,
    /// The folded stems of the programs that a `RUN` names as r-code
    /// (`RUN dir/prog.r` gives `prog`), also through a handle. The runtime
    /// runs the compiled program, and no search follows that to its source.
    pub rcode_runs: std::collections::BTreeSet<String>,
    /// `ADD-SUPER-PROCEDURE`: a super procedure can supply a routine that a
    /// program runs and does not declare.
    pub adds_super_procedure: bool,
    /// The folded strings in the `SUBSCRIBE`, `UNSUBSCRIBE`, `PUBLISH` and
    /// `RUN-PROCEDURE` statements: each can name a routine that runs by that
    /// name when the event comes.
    pub event_names: std::collections::BTreeSet<String>,
    /// One of those statements names its event with no string: any routine.
    pub event_computed: bool,
    /// The folded strings that are one name, or a list of names with commas
    /// and no space, such as a callback name. A string can name a routine
    /// that a call runs by that name.
    pub name_strings: std::collections::BTreeSet<String>,
}

impl DynamicCalls {
    /// Whether the file makes no such call. The names of its plain `RUN`s are
    /// no call of this kind.
    pub fn is_empty(&self) -> bool {
        let mut calls = self.clone();
        calls.plain_runs.clear();
        calls.name_strings.clear();
        calls == DynamicCalls::default()
    }

    /// Join the calls of another file into these.
    pub fn absorb(&mut self, other: &DynamicCalls) {
        self.run_value |= other.run_value;
        self.dynamic_new |= other.dynamic_new;
        self.dynamic_invoke |= other.dynamic_invoke;
        self.dynamic_property |= other.dynamic_property;
        self.reflection |= other.reflection;
        self.member_reflection |= other.member_reflection;
        self.subscribed.extend(other.subscribed.iter().cloned());
        self.subscribed_computed |= other.subscribed_computed;
        self.dynamic_function |= other.dynamic_function;
        self.dynamic_function_computed |= other.dynamic_function_computed;
        self.unfollowed.extend(other.unfollowed.iter().cloned());
        self.unfollowed_any |= other.unfollowed_any;
        self.plain_runs.extend(other.plain_runs.iter().cloned());
        self.rcode_runs.extend(other.rcode_runs.iter().cloned());
        self.adds_super_procedure |= other.adds_super_procedure;
        self.event_names.extend(other.event_names.iter().cloned());
        self.event_computed |= other.event_computed;
        self.name_strings.extend(other.name_strings.iter().cloned());
    }

    /// Whether a string of the workspace is the name `name`, or one name of a
    /// list.
    pub fn string_names(&self, name: &str) -> bool {
        self.name_strings.contains(&name.to_ascii_lowercase())
    }

    /// Whether a member `name` can be reached by a string that is its name: by
    /// a `Subscribe` of it, or by a call that reads a member name from a value.
    pub fn member_read_by_string(&self, name: &str) -> bool {
        let reads = self.dynamic_invoke
            || self.dynamic_property
            || self.member_reflection
            || self.subscribed_computed;
        self.subscribed.contains(&name.to_ascii_lowercase()) || reads && self.string_names(name)
    }

    /// Whether a `RUN` of the workspace names r-code of the program whose file
    /// has the stem `stem`.
    pub fn runs_rcode_of(&self, stem: &str) -> bool {
        self.rcode_runs.contains(&stem.to_ascii_lowercase())
    }

    /// Whether a super procedure that the workspace adds can supply the
    /// routine `name` of `program` to a `RUN` that does not name that program:
    /// one with no declaration, or one through a handle of another program.
    pub fn supplied_by_super(&self, name: &str, program: &Path) -> bool {
        if !self.adds_super_procedure {
            return false;
        }
        let name = name.to_ascii_lowercase();
        let program = program_key(&program.to_string_lossy());
        self.plain_runs
            .range((name.clone(), String::new())..)
            .take_while(|(routine, _)| *routine == name)
            .any(|(_, written)| {
                let written = program_key(written);
                let run_of_it = program
                    .strip_suffix(written.as_str())
                    .is_some_and(|dir| dir.is_empty() || dir.ends_with('/'));
                written.is_empty() || !run_of_it
            })
    }

    /// Whether an event statement of the workspace can run a routine named
    /// `name`.
    pub fn names_event(&self, name: &str) -> bool {
        self.event_computed || self.names_event_string(name)
    }

    /// Whether a string of an event statement of the workspace is `name`.
    pub fn names_event_string(&self, name: &str) -> bool {
        self.event_names.contains(&name.to_ascii_lowercase())
    }

    /// Whether a call through a handle that is not followed or a super
    /// procedure can call a routine named `name`.
    pub fn unfollowed_names(&self, name: &str) -> bool {
        self.unfollowed_any || self.unfollowed.contains(&name.to_ascii_lowercase())
    }

    /// Whether a `Subscribe` of the workspace can run a method named `name`.
    pub fn subscribes(&self, name: &str) -> bool {
        self.subscribed_computed || self.subscribed.contains(&name.to_ascii_lowercase())
    }
}

/// A program name or path as two spellings of one program compare: folded, with
/// `/`, without the extension.
fn program_key(program: &str) -> String {
    let mut key = program.to_ascii_lowercase().replace('\\', "/");
    for extension in [".p", ".w", ".r"] {
        if let Some(stem) = key.strip_suffix(extension) {
            key.truncate(stem.len());
            break;
        }
    }
    key
}

impl FileCalls {
    /// The calls of a parsed file. `tokens` are the tokens `program` was
    /// parsed from (`oxabl_lexer::tokenize(source)`).
    pub fn extract(
        program: StmtList,
        pools: &AstPools,
        source: &str,
        tokens: &[Token],
    ) -> FileCalls {
        oxabl_common::test_tally::count(oxabl_common::test_tally::FILE_CALLS);
        let mut decls = Decls::default();
        walk(program, pools, &mut |s| {
            decls.statement(s, pools, source, tokens)
        });
        let mut out = FileCalls {
            procedures: decls.procedures.iter().map(|&p| p.to_owned()).collect(),
            functions: decls.functions.iter().map(|&f| f.to_owned()).collect(),
            ..FileCalls::default()
        };
        let mut facts = Facts::default();
        walk(program, pools, &mut |s| {
            for (target, in_handle) in persistent_runs(s) {
                match target {
                    // A program by a computed name.
                    PersistentRunTarget::Value(value) => {
                        facts.dynamic.run_value = true;
                        facts.blockers.push(run_value(pools, *value, s.span));
                    }
                    PersistentRunTarget::Name(name) => out.sites.push(CallSite {
                        at: s.span,
                        kind: CallKind::Persistent,
                        target: literal_target(
                            pools.name(name.name),
                            in_handle,
                            pools,
                            tokens,
                            &decls,
                        ),
                    }),
                }
            }
            if let Some(tail) = &s.skipped_tail {
                skipped_runs(source, tokens, tail.span, &mut facts);
            }
            if let StatementKind::Run {
                target: RunTarget::Dynamic(value),
                ..
            } = &s.kind
            {
                facts.dynamic.run_value = true;
                facts.blockers.push(run_value(pools, *value, s.span));
            }
            out.sites.extend(run_site(s, pools, tokens, &decls));
        });
        expression_calls(source, tokens, &decls, &mut out.sites, &mut facts);
        note_event_names(source, tokens, &mut facts);
        note_name_facts(source, tokens, &mut facts);
        note_site_names(&out.sites, decls.class, &mut facts);
        out.sites.sort_by_key(|s| (s.at.start, s.at.end));
        if let Some(dropped) = out.sites.get(MAX_SITES) {
            facts.blockers.push(Blocker {
                at: dropped.at,
                cause: Cause::TooManyCalls,
            });
            out.sites.truncate(MAX_SITES);
            out.truncated = true;
            facts.dynamic.unfollowed_any = true;
        }
        out.blockers = once_each(facts.blockers);
        out.dynamic = facts.dynamic;
        out
    }
}

/// The blocker of `VALUE(value)` in the statement at `statement`.
fn run_value(pools: &AstPools, value: ExprId, statement: Span) -> Blocker {
    let value = pools.expr(value);
    let at = if value.span.start < value.span.end {
        value.span
    } else {
        statement
    };
    Blocker {
        at,
        cause: Cause::RunValue {
            literal: matches!(value.kind, ExpressionKind::Literal(Literal::String(_))),
        },
    }
}

/// The blockers in source order. A statement and a word of it can both name
/// one call (`RUN SUPER`): the outer one stays.
fn once_each(mut blockers: Vec<Blocker>) -> Vec<Blocker> {
    blockers.sort_by_key(|b| (b.at.start, std::cmp::Reverse(b.at.end)));
    blockers.dedup_by(|next, kept| next.cause == kept.cause && next.at.end <= kept.at.end);
    blockers.truncate(MAX_SITES);
    blockers
}

/// The names the file declares that a call may name. Each is looked up once
/// for a token or a `RUN`, so no lookup searches a list.
#[derive(Default)]
struct Decls<'a> {
    /// In source order, for [`FileCalls::procedures`].
    procedures: Vec<&'a str>,
    /// In source order, for [`FileCalls::functions`].
    functions: Vec<&'a str>,
    procedure_names: FxHashSet<CaselessName<'a>>,
    function_names: FxHashSet<CaselessName<'a>>,
    methods: FxHashSet<CaselessName<'a>>,
    /// Procedures declared `EXTERNAL`.
    libraries: FxHashSet<CaselessName<'a>>,
    /// Procedures and functions declared `IN h` or `IN SUPER`, with whether
    /// the first such declaration says `SUPER`.
    delegated: FxHashMap<CaselessName<'a>, bool>,
    /// Handles set by `RUN program PERSISTENT SET h`: the first program, and
    /// whether every other one is the same.
    persistent: FxHashMap<CaselessName<'a>, (&'a str, bool)>,
    /// Handles written any other way.
    other_writes: FxHashSet<CaselessName<'a>>,
    /// Names declared `AS HANDLE`, `WIDGET-HANDLE` or `COM-HANDLE`, and
    /// `TABLE-HANDLE` / `DATASET-HANDLE` parameters.
    handles: FxHashSet<CaselessName<'a>>,
    /// Where routine definitions write their names: not calls.
    definitions: FxHashSet<u32>,
    /// Whether the file declares a class.
    class: bool,
}

/// Whether a declared type is a handle.
fn is_handle(t: &TypeSource) -> bool {
    matches!(t, TypeSource::Explicit(DataType::Handle | DataType::Com))
}

impl<'a> Decls<'a> {
    fn statement(&mut self, s: &Statement, pools: &'a AstPools, source: &'a str, tokens: &[Token]) {
        match &s.kind {
            StatementKind::Procedure {
                name,
                is_prototype,
                is_external,
                ..
            } => {
                let text = pools.ident(*name);
                if *is_external {
                    self.libraries.insert(CaselessName(text));
                } else if *is_prototype {
                    let sup = delegated_to_super(source, tokens, s.span);
                    self.delegate(text, sup);
                } else {
                    self.procedures.push(text);
                    self.procedure_names.insert(CaselessName(text));
                }
            }
            StatementKind::Function { name, body, .. } => {
                let text = pools.ident(*name);
                if !body.is_empty() {
                    self.function(text);
                } else if let Some(sup) = prototype_in(source, tokens, s.span) {
                    self.delegate(text, sup);
                } else if !self.function_names.contains(&CaselessName(text)) {
                    // A FORWARD declaration, or a definition with no statements.
                    self.function(text);
                }
            }
            StatementKind::Class { .. } => self.class = true,
            StatementKind::Method { name, .. } => {
                self.methods.insert(CaselessName(pools.ident(*name)));
                self.definitions.insert(name.span.start);
            }
            StatementKind::Run {
                target: RunTarget::Literal { name, .. },
                persistent_handle: Some(h),
                ..
            } => {
                if let Some(hn) = handle_name(*h, pools) {
                    let program = pools.name(*name);
                    let (first, all_same) = self
                        .persistent
                        .entry(CaselessName(hn))
                        .or_insert((program, true));
                    *all_same &= same(first, program);
                }
            }
            StatementKind::Run {
                persistent_handle: Some(h),
                ..
            } => {
                if let Some(hn) = handle_name(*h, pools) {
                    self.other_writes.insert(CaselessName(hn));
                }
            }
            _ => {}
        }
        match &s.kind {
            StatementKind::VariableDeclaration {
                name, type_source, ..
            } if is_handle(type_source) => self.handle(pools.ident(*name)),
            StatementKind::DefineParameter {
                param_type:
                    ParameterType::Variable {
                        name, type_source, ..
                    },
                ..
            } if is_handle(type_source) => self.handle(pools.ident(*name)),
            StatementKind::DefineParameter {
                param_type: ParameterType::Handle { name, .. },
                ..
            } => self.handle(pools.ident(*name)),
            StatementKind::DefineTempTable(def) => {
                for f in def.fields.iter().filter(|f| is_handle(&f.type_source)) {
                    self.handle(pools.ident(f.name));
                }
            }
            StatementKind::Property(def)
                if matches!(def.data_type, DataType::Handle | DataType::Com) =>
            {
                self.handle(pools.ident(def.name))
            }
            _ => {}
        }
        // Any other write to a name: an assignment, an OUTPUT argument, a
        // parameter or shared definition.
        match &s.kind {
            StatementKind::Assignment { target, .. } => self.write(*target, pools),
            StatementKind::Assign { assignments } => {
                for p in pools.assigns(*assignments) {
                    self.write(p.target, pools);
                }
            }
            StatementKind::Run { arguments, .. } => {
                for a in pools.run_args(*arguments) {
                    if matches!(
                        a.direction,
                        ParameterDirection::Output | ParameterDirection::InputOutput
                    ) {
                        self.write(a.expression, pools);
                    }
                }
            }
            StatementKind::VariableDeclaration {
                name,
                is_shared,
                is_new_shared,
                is_new_global_shared,
                ..
            } if *is_shared || *is_new_shared || *is_new_global_shared => {
                self.other_writes.insert(CaselessName(pools.ident(*name)));
            }
            StatementKind::DefineParameter { .. } => {
                if let Some(name) = parameter_name(source, tokens, s.span) {
                    self.other_writes.insert(CaselessName(name));
                }
            }
            _ => {}
        }
    }

    fn write(&mut self, target: ExprId, pools: &'a AstPools) {
        if let Some(n) = handle_name(target, pools) {
            self.other_writes.insert(CaselessName(n));
        }
    }

    fn function(&mut self, name: &'a str) {
        self.functions.push(name);
        self.function_names.insert(CaselessName(name));
    }

    fn handle(&mut self, name: &'a str) {
        self.handles.insert(CaselessName(name));
    }

    fn delegate(&mut self, name: &'a str, to_super: bool) {
        self.delegated.entry(CaselessName(name)).or_insert(to_super);
    }

    /// The program every `PERSISTENT SET` of the handle runs, when there is
    /// exactly one and nothing else writes the handle.
    fn handle_program(&self, handle: &str) -> Option<&'a str> {
        let handle = CaselessName(handle);
        if self.other_writes.contains(&handle) {
            return None;
        }
        let &(program, all_same) = self.persistent.get(&handle)?;
        all_same.then_some(program)
    }
}

fn same(a: &str, b: &str) -> bool {
    a.eq_ignore_ascii_case(b)
}

/// Whether the handle expression of a `RUN ... IN` is `THIS-PROCEDURE` alone,
/// not a member of it (`THIS-PROCEDURE:INSTANTIATING-PROCEDURE`).
pub fn is_this_procedure(tokens: &[Token], handle: &Expression) -> bool {
    let mut it = tokens_in(tokens, handle.span);
    it.next().is_some_and(|t| t.kind == Kind::ThisProcedure) && it.next().is_none()
}

/// The name of a plain variable expression.
fn handle_name(e: ExprId, pools: &AstPools) -> Option<&str> {
    match &pools.expr(e).kind {
        ExpressionKind::Identifier(id) => Some(pools.ident(*id)),
        _ => None,
    }
}

/// Significant tokens (no comments) within `span`.
fn tokens_in(tokens: &[Token], span: Span) -> impl Iterator<Item = &Token> {
    let from = tokens.partition_point(|t| t.start < span.start);
    tokens[from..]
        .iter()
        .take_while(move |t| t.end <= span.end && t.kind != Kind::Eof)
        .filter(|t| t.kind != Kind::Comment)
}

fn text<'a>(source: &'a str, t: &Token) -> &'a str {
    source.get(t.range()).unwrap_or("")
}

/// For a procedure prototype: whether it is declared `IN SUPER`.
fn delegated_to_super(source: &str, tokens: &[Token], span: Span) -> bool {
    prototype_in(source, tokens, span).unwrap_or(false)
}

/// For a routine prototype: `Some(true)` for `IN SUPER`, `Some(false)` for
/// `IN h`, `None` when it has no `IN` phrase at the top level.
fn prototype_in(source: &str, tokens: &[Token], span: Span) -> Option<bool> {
    let mut depth = 0i32;
    let mut it = tokens_in(tokens, span);
    while let Some(t) = it.next() {
        match t.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => depth -= 1,
            Kind::KwIn if depth == 0 => {
                return Some(it.next().is_some_and(|n| same(text(source, n), "super")));
            }
            _ => {}
        }
    }
    None
}

/// The name a `DEFINE PARAMETER` statement defines: the word after
/// `PARAMETER`.
fn parameter_name<'a>(source: &'a str, tokens: &[Token], span: Span) -> Option<&'a str> {
    let mut it = tokens_in(tokens, span);
    it.find(|t| t.kind == Kind::Parameter)?;
    let t = it.next()?;
    (t.kind != Kind::Buffer && t.kind != Kind::Table && t.kind != Kind::TableHandle)
        .then(|| text(source, t))
}

/// The call a `RUN` or `PUBLISH` statement makes.
fn run_site(s: &Statement, pools: &AstPools, tokens: &[Token], decls: &Decls) -> Option<CallSite> {
    if let StatementKind::Run {
        target,
        in_handle,
        persistent,
        asynchronous,
        ..
    } = &s.kind
    {
        let kind = if *asynchronous || on_server(tokens, s.span) {
            CallKind::Remote
        } else if *persistent {
            CallKind::Persistent
        } else {
            CallKind::Run
        };
        let target = match target {
            RunTarget::Dynamic(_) => CallTarget::Unknown {
                name: None,
                reason: UnknownCall::Dynamic,
            },
            RunTarget::Literal { name, .. } => {
                literal_target(pools.name(*name), *in_handle, pools, tokens, decls)
            }
        };
        return Some(CallSite {
            at: s.span,
            kind,
            target,
        });
    }
    let first = tokens_in(tokens, s.span).next()?;
    (first.kind == Kind::Publish).then_some(CallSite {
        at: s.span,
        kind: CallKind::Publish,
        target: CallTarget::Unknown {
            name: None,
            reason: UnknownCall::Event,
        },
    })
}

/// What a `RUN` of a literal name calls, with the `IN handle` of the call if
/// it has one. A `PERSISTENT RUN` of a trigger names its target the same way.
fn literal_target(
    name: &str,
    in_handle: Option<ExprId>,
    pools: &AstPools,
    tokens: &[Token],
    decls: &Decls,
) -> CallTarget {
    if name.contains('{') {
        return CallTarget::Unknown {
            name: Some(name.to_owned()),
            reason: UnknownCall::Unexpanded,
        };
    }
    match in_handle {
        Some(h) if is_this_procedure(tokens, pools.expr(h)) => internal(name, decls),
        Some(h) => match handle_name(h, pools).and_then(|hn| decls.handle_program(hn)) {
            Some(program) => CallTarget::InProgram {
                program: program.to_string(),
                procedure: name.to_owned(),
            },
            None => CallTarget::Unknown {
                name: Some(name.to_owned()),
                reason: UnknownCall::Handle,
            },
        },
        None if same(name, "super") => CallTarget::Unknown {
            name: None,
            reason: UnknownCall::Super,
        },
        None => internal(name, decls),
    }
}

/// The `PERSISTENT RUN` triggers of a statement, with the `IN handle` of each:
/// of an `ON` statement, or of the `TRIGGERS:` of a widget `CREATE`.
fn persistent_runs(s: &Statement) -> impl Iterator<Item = (&PersistentRunTarget, Option<ExprId>)> {
    let (on, created): (Option<&OnAction>, &[WidgetTrigger]) = match &s.kind {
        StatementKind::On {
            kind: OnKind::UiEvent { action, .. } | OnKind::DbEvent { action, .. },
        } => (Some(action), &[]),
        StatementKind::Create {
            target: CreateTarget::Handle(create),
            ..
        } => (None, &create.triggers),
        _ => (None, &[]),
    };
    on.into_iter()
        .chain(created.iter().map(|trigger| &trigger.action))
        .filter_map(|action| match action {
            OnAction::PersistentRun {
                procedure,
                in_handle,
                ..
            } => Some((procedure, *in_handle)),
            _ => None,
        })
}

/// The `RUN`s in a tail that the parser reads and drops, such as the body of an
/// `EDITING:` block. No handle is followed there.
fn skipped_runs(source: &str, tokens: &[Token], tail: Span, facts: &mut Facts) {
    let Facts { dynamic, blockers } = facts;
    let mut it = tokens_in(tokens, tail).peekable();
    while let Some(t) = it.next() {
        if t.kind != Kind::Run {
            continue;
        }
        let Some(first) = it.next() else { return };
        if same(text(source, first), "value")
            && it.peek().is_some_and(|n| n.kind == Kind::LeftParen)
        {
            dynamic.run_value = true;
            blockers.push(skipped_value(&mut it, first));
            continue;
        }
        // The name runs to the next white space, `(` or end of statement.
        let mut end = first.end;
        while let Some(next) = it
            .next_if(|n| n.start == end && n.kind != Kind::LeftParen && !ends_statement(source, n))
        {
            end = next.end;
        }
        let written = source
            .get(first.start as usize..end as usize)
            .unwrap_or("")
            .trim_matches(['"', '\'']);
        let name = written.to_ascii_lowercase();
        let (mut in_handle, mut last) = (false, end);
        while let Some(next) = it.next_if(|n| !ends_statement(source, n) && n.kind != Kind::Run) {
            in_handle |= next.kind == Kind::KwIn;
            last = next.end;
        }
        let at = Span {
            start: t.start,
            end: last,
        };
        if name == "super" {
            dynamic.unfollowed_any = true;
            blockers.push(Blocker {
                at,
                cause: Cause::Super,
            });
        } else if in_handle {
            blockers.push(Blocker {
                at,
                cause: Cause::Unfollowed(written.to_owned()),
            });
            dynamic.unfollowed.insert(name);
        } else {
            dynamic.plain_runs.insert((name, String::new()));
        }
    }
}

/// The blocker of the `(expression)` that `it` is at, after the word `VALUE`.
fn skipped_value<'a>(it: &mut impl Iterator<Item = &'a Token>, value: &Token) -> Blocker {
    let (mut depth, mut count, mut only_string, mut end) = (0u32, 0u32, false, value.end);
    for t in it {
        end = t.end;
        match t.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => depth = depth.saturating_sub(1),
            _ => {}
        }
        if depth == 0 {
            break;
        }
        if count == 0 && t.kind == Kind::LeftParen {
            count = 1;
        } else {
            only_string = count == 1 && t.kind == Kind::StringLiteral;
            count += 1;
        }
    }
    Blocker {
        at: Span {
            start: value.start,
            end,
        },
        cause: Cause::RunValue {
            literal: only_string && count == 2,
        },
    }
}

/// Whether `t` is the period that ends a statement.
fn ends_statement(source: &str, t: &Token) -> bool {
    t.kind == Kind::Period
        && source
            .as_bytes()
            .get(t.end as usize)
            .is_none_or(u8::is_ascii_whitespace)
}

/// A `RUN name` without a handle: an internal procedure of the file, a
/// prototype, or another program.
fn internal(name: &str, decls: &Decls) -> CallTarget {
    let key = CaselessName(name);
    if decls.procedure_names.contains(&key) {
        return CallTarget::Procedure(name.to_string());
    }
    if decls.libraries.contains(&key) {
        return CallTarget::Library(name.to_string());
    }
    if let Some(sup) = decls.delegated.get(&key) {
        return CallTarget::Unknown {
            name: Some(name.to_string()),
            reason: if *sup {
                UnknownCall::Super
            } else {
                UnknownCall::Handle
            },
        };
    }
    CallTarget::Program(name.to_string())
}

/// Whether a `RUN` has an `ON [SERVER] h` phrase naming another session.
/// `ON [SERVER] SESSION` is the local session.
fn on_server(tokens: &[Token], span: Span) -> bool {
    let mut depth = 0i32;
    let mut it = tokens_in(tokens, span);
    while let Some(t) = it.next() {
        match t.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => depth -= 1,
            Kind::On if depth == 0 => {
                let mut next = it.next().map(|t| t.kind);
                if next == Some(Kind::Server) {
                    next = it.next().map(|t| t.kind);
                }
                let after = it.next().map(|t| t.kind);
                return next != Some(Kind::Session) || after == Some(Kind::Colon);
            }
            _ => {}
        }
    }
    false
}

/// Receivers whose methods never touch the database: system handles.
fn harmless_receiver(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::ErrorStatus
            | Kind::Session
            | Kind::FileInfo
            | Kind::Compiler
            | Kind::LogManager
            | Kind::SecurityPolicy
            | Kind::Clipboard
            | Kind::Debugger
            | Kind::Profiler
            | Kind::RcodeInformation
            | Kind::LastEvent
            | Kind::Focus
            | Kind::ActiveWindow
            | Kind::CurrentWindow
            | Kind::DefaultWindow
            | Kind::Frame
            | Kind::Browse
            | Kind::KwSelf
    )
}

/// System handles the lexer reads as plain names.
const SYSTEM_HANDLE_WORDS: [&str; 8] = [
    "source-procedure",
    "target-procedure",
    "web-context",
    "color-table",
    "font-table",
    "audit-control",
    "audit-policy",
    "rcode-info",
];

/// What a method is called on.
enum Receiver {
    /// A handle: a system handle, a variable, parameter, field or property
    /// declared as one, or a `BUFFER`, `QUERY`, `FRAME`, ... reference. Its
    /// methods are built in.
    Handle,
    /// `THIS-OBJECT`.
    This,
    /// Anything else: an object, or a name the file does not declare.
    Object,
}

/// The root of the receiver chain that ends at the colon at `colon`:
/// `h:BUFFER-FIELD("f"):BUFFER-VALUE(` has the root `h`.
fn receiver(source: &str, toks: &[&Token], colon: usize, decls: &Decls) -> Receiver {
    let mut j = colon;
    // Walk back over `name`, `name(...)`, `[...]` and `:` / `::` links.
    loop {
        if j == 0 {
            return Receiver::Object;
        }
        j -= 1;
        if matches!(toks[j].kind, Kind::RightParen | Kind::RightBracket) {
            let mut depth = 0i32;
            loop {
                match toks[j].kind {
                    Kind::RightParen | Kind::RightBracket => depth += 1,
                    Kind::LeftParen | Kind::LeftBracket => depth -= 1,
                    _ => {}
                }
                if depth == 0 || j == 0 {
                    break;
                }
                j -= 1;
            }
            if j == 0 {
                return Receiver::Object;
            }
            j -= 1;
        }
        let t = toks[j];
        let linked = j > 0
            && matches!(toks[j - 1].kind, Kind::Colon | Kind::DoubleColon)
            && toks[j - 1].end == t.start;
        if linked {
            j -= 1;
            continue;
        }
        if j > 0
            && matches!(
                toks[j - 1].kind,
                Kind::Buffer
                    | Kind::Query
                    | Kind::Frame
                    | Kind::Browse
                    | Kind::TempTable
                    | Kind::Dataset
                    | Kind::DataSource
                    | Kind::Menu
                    | Kind::SubMenu
                    | Kind::MenuItem
            )
        {
            return Receiver::Handle;
        }
        if t.kind == Kind::ThisObject {
            return Receiver::This;
        }
        if harmless_receiver(t.kind) || t.kind == Kind::ThisProcedure {
            return Receiver::Handle;
        }
        let name = text(source, t).to_ascii_lowercase();
        if SYSTEM_HANDLE_WORDS.contains(&name.as_str()) {
            return Receiver::Handle;
        }
        let field = name.rsplit('.').next().unwrap_or(&name);
        if decls.handles.contains(&CaselessName(&name))
            || decls.handles.contains(&CaselessName(field))
        {
            return Receiver::Handle;
        }
        return Receiver::Object;
    }
}

/// Whether the token at `at` is the attribute or method name after a colon
/// that is written with no space: `h:Subscribe(`, not the `DO:` that ends a
/// block header before a statement that starts with the same word.
fn after_attribute_colon(tokens: &[Token], at: usize) -> bool {
    at > 0 && tokens[at - 1].kind == Kind::Colon && tokens[at - 1].end == tokens[at].start
}

/// Whether `content`, of a string, is `name` or a list of names that holds it.
pub fn is_named_by(content: &str, name: &str) -> bool {
    is_name_list(content)
        && content
            .split(',')
            .any(|part| part.eq_ignore_ascii_case(name))
}

/// The string literals of `source` that are `name`, or a list that holds it.
pub fn name_strings(source: &str, name: &str) -> Vec<Span> {
    oxabl_lexer::tokenize(source)
        .iter()
        .filter(|token| token.kind == Kind::StringLiteral)
        .filter(|token| {
            token
                .text(source)
                .is_some_and(|content| is_named_by(content, name))
        })
        .map(|token| Span {
            start: token.start,
            end: token.end,
        })
        .collect()
}

/// Whether `content` is a name, or a list of names with commas and no space.
fn is_name_list(content: &str) -> bool {
    !content.is_empty()
        && content.len() <= 128
        && content.bytes().all(|b| {
            b.is_ascii_alphanumeric() || matches!(b, b'#' | b'$' | b'%' | b'&' | b'-' | b'_' | b',')
        })
}

/// The strings that can name a routine, and the callbacks that name one with
/// no string.
fn note_name_facts(source: &str, tokens: &[Token], facts: &mut Facts) {
    let Facts { dynamic, blockers } = facts;
    let mut computed = |dynamic: &mut DynamicCalls, token: &Token, word| {
        dynamic.event_computed = true;
        blockers.push(Blocker {
            at: Span {
                start: token.start,
                end: token.end,
            },
            cause: Cause::ComputedName(word),
        });
    };
    for (at, token) in tokens.iter().enumerate() {
        match token.kind {
            Kind::StringLiteral => {
                let content = token.text(source).unwrap_or_default();
                if is_name_list(content) {
                    for part in content.split(',').filter(|part| !part.is_empty()) {
                        dynamic.name_strings.insert(part.to_ascii_lowercase());
                    }
                }
            }
            // `EVENT-PROCEDURE expr` of an asynchronous `RUN`, or the
            // attribute of that name: any routine of the handle's program.
            Kind::EventProcedure => {
                let mut next = at + 1;
                if tokens.get(next).is_some_and(|t| t.kind == Kind::Equals) {
                    next += 1;
                }
                if tokens
                    .get(next)
                    .is_none_or(|t| t.kind != Kind::StringLiteral)
                {
                    computed(dynamic, token, "EVENT-PROCEDURE");
                }
            }
            _ if after_attribute_colon(tokens, at) => {
                let word = text(source, token);
                let callback = CALLBACK_METHODS
                    .iter()
                    .find(|(method, _)| word.eq_ignore_ascii_case(method));
                if let Some(&(method, arg)) = callback
                    && !argument_is_string(tokens, at + 1, arg)
                {
                    computed(dynamic, token, method);
                }
            }
            _ => {}
        }
    }
}

/// The methods that register a routine of a program as a callback, with the
/// index of the argument that names it.
const CALLBACK_METHODS: [(&str, usize); 4] = [
    ("SET-CALLBACK", 1),
    ("SET-CALLBACK-PROCEDURE", 1),
    ("SET-READ-RESPONSE-PROCEDURE", 0),
    ("SET-CONNECT-PROCEDURE", 0),
];

/// Whether argument `index` of the call whose `(` is the token at `open` is
/// one string literal. A call with no such argument is not one.
fn argument_is_string(tokens: &[Token], open: usize, index: usize) -> bool {
    if tokens.get(open).is_none_or(|t| t.kind != Kind::LeftParen) {
        return false;
    }
    let (mut depth, mut arg, mut first, mut len) = (0i32, 0usize, None, 0usize);
    for token in &tokens[open + 1..] {
        match token.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen if depth == 0 => break,
            Kind::RightParen => depth -= 1,
            Kind::Comma if depth == 0 => {
                arg += 1;
                continue;
            }
            Kind::Eof => break,
            _ => {}
        }
        if arg == index {
            first.get_or_insert(token.kind);
            len += 1;
        }
    }
    len == 1 && first == Some(Kind::StringLiteral)
}

/// The names that a rename must not change under a call that no search
/// follows: a call through a handle or a super procedure, and a `RUN` of a
/// name that no file of the unit declares. A method call runs no procedure and
/// no function, and `SUPER` in a class (`class`) calls a superclass.
fn note_site_names(sites: &[CallSite], class: bool, facts: &mut Facts) {
    let Facts { dynamic, blockers } = facts;
    for site in sites {
        match &site.target {
            CallTarget::Unknown {
                name: None,
                reason: UnknownCall::Super,
            } if class => {}
            CallTarget::Unknown {
                name,
                reason: UnknownCall::Handle | UnknownCall::Super,
            } => {
                let name = name.as_deref().map(|name| name.trim_matches(['"', '\'']));
                match name {
                    Some(name) => {
                        dynamic.unfollowed.insert(name.to_ascii_lowercase());
                    }
                    None => dynamic.unfollowed_any = true,
                }
                blockers.push(Blocker {
                    at: site.at,
                    cause: name.map_or(Cause::Super, |name| Cause::Unfollowed(name.to_owned())),
                });
            }
            CallTarget::Program(name) => {
                let folded = name.trim_matches(['"', '\'']).to_ascii_lowercase();
                dynamic.plain_runs.insert((folded, String::new()));
                dynamic.rcode_runs.extend(rcode_stem(name));
            }
            CallTarget::InProgram { program, procedure } => {
                dynamic.rcode_runs.extend(rcode_stem(program));
                dynamic.plain_runs.insert((
                    procedure.trim_matches(['"', '\'']).to_ascii_lowercase(),
                    program.trim_matches(['"', '\'']).to_ascii_lowercase(),
                ));
            }
            _ => {}
        }
    }
}

/// The folded stem of a program that `target` names as r-code, if it does.
fn rcode_stem(target: &str) -> Option<String> {
    let target = target.trim_matches(['"', '\'']);
    if !crate::search::names_rcode(target) {
        return None;
    }
    let last = target.rsplit(['/', '\\']).next()?;
    let (stem, _) = last.rsplit_once('.')?;
    Some(stem.to_ascii_lowercase())
}

/// The strings of the event statements, and `ADD-SUPER-PROCEDURE`: names that a
/// routine runs by at run time, in any file of the workspace.
fn note_event_names(source: &str, tokens: &[Token], facts: &mut Facts) {
    let Facts { dynamic, blockers } = facts;
    const ADD_SUPER: &str = "add-super-procedure";
    for (at, token) in tokens.iter().enumerate() {
        let word = text(source, token);
        let mut block = |cause| {
            blockers.push(Blocker {
                at: Span {
                    start: token.start,
                    end: token.end,
                },
                cause,
            });
        };
        // The method can be abbreviated to `add-super`.
        if (9..=ADD_SUPER.len()).contains(&word.len())
            && ADD_SUPER[..word.len()].eq_ignore_ascii_case(word)
        {
            dynamic.adds_super_procedure = true;
            block(Cause::AddSuperProcedure);
        }
        if !matches!(
            token.kind,
            Kind::Subscribe | Kind::Unsubscribe | Kind::Publish | Kind::RunProcedure
        ) || after_attribute_colon(tokens, at)
        {
            // Not an event statement: a method of that name, as in
            // `oEvent:Subscribe(...)`, which `subscribed` covers.
            continue;
        }
        if token.kind == Kind::RunProcedure {
            // The local name of a subscription is a character expression: only
            // a string says the name.
            match tokens.get(at + 1) {
                Some(next) if next.kind == Kind::StringLiteral => {
                    let name = next.text(source).unwrap_or_default();
                    dynamic.event_names.insert(name.to_ascii_lowercase());
                }
                _ => {
                    dynamic.event_computed = true;
                    block(Cause::ComputedName("RUN-PROCEDURE"));
                }
            }
            continue;
        }
        let mut named = false;
        for next in &tokens[at + 1..] {
            if next.kind == Kind::Eof || ends_statement(source, next) {
                break;
            }
            if next.kind == Kind::StringLiteral {
                named = true;
                let name = next.text(source).unwrap_or_default();
                dynamic.event_names.insert(name.to_ascii_lowercase());
            }
        }
        // A computed name of a subscription can be any routine. A `PUBLISH`
        // or an `UNSUBSCRIBE` runs nothing by its own name.
        if !named && token.kind == Kind::Subscribe {
            dynamic.event_computed = true;
            block(Cause::ComputedName("SUBSCRIBE"));
        }
    }
}

/// The string form of `Subscribe`: its second argument, from the token at
/// `from` (after the parenthesis), is the name of a method of the subscriber.
/// The form with one argument names the method by symbol and is not read here.
/// A class event's `Subscribe` and `Unsubscribe` take one or two arguments, so
/// a call with three or more is a method of another class that has the name,
/// and names no subscriber.
fn note_subscribe(source: &str, toks: &[&Token], from: usize, dynamic: &mut DynamicCalls) {
    let mut depth = 0i32;
    let mut arg = 0;
    let mut second: Vec<&Token> = Vec::new();
    for t in &toks[from.min(toks.len())..] {
        match t.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen if depth == 0 => break,
            Kind::RightParen => depth -= 1,
            Kind::Comma if depth == 0 => {
                arg += 1;
                if arg > 1 {
                    return;
                }
                continue;
            }
            _ => {}
        }
        if arg == 1 {
            second.push(t);
        }
    }
    match second.as_slice() {
        [] => {}
        [only] if only.kind == Kind::StringLiteral => {
            let name = only.text(source).unwrap_or_default();
            dynamic.subscribed.insert(name.to_ascii_lowercase());
        }
        _ => dynamic.subscribed_computed = true,
    }
}

/// Whether `word` is a method of `Progress.Lang.Class` that gives a class by
/// a name that the caller computes.
fn is_class_reflection(word: &str) -> bool {
    ["GetClass", "GetConstructor", "GetConstructors"]
        .iter()
        .any(|name| word.eq_ignore_ascii_case(name))
}

/// Whether `word` is a reflection method that reaches a member by a name that
/// the caller computes, or lists every member of a class.
fn is_member_reflection(word: &str) -> bool {
    [
        "GetMethod",
        "GetMethods",
        "GetProperty",
        "GetProperties",
        "GetEvent",
        "GetEvents",
        "GetVariable",
        "GetVariables",
        "Invoke",
        "GetPropertyValue",
        "SetPropertyValue",
    ]
    .iter()
    .any(|name| word.eq_ignore_ascii_case(name))
}

/// Whether the arguments of a `DYNAMIC-FUNCTION`, from the token after its
/// `(`, begin with a name in one string.
fn names_one_string(source: &str, arguments: &[&Token]) -> bool {
    let [name, after, ..] = arguments else {
        return false;
    };
    name.kind == Kind::StringLiteral
        && name.text(source).is_some_and(is_name_list)
        && matches!(after.kind, Kind::RightParen | Kind::Comma | Kind::KwIn)
}

/// Function and method calls in expressions, found in the tokens: a name of
/// a function of the file, `DYNAMIC-FUNCTION(`, `DYNAMIC-INVOKE(`,
/// `DYNAMIC-NEW`, `SUPER(` in a function, and `x:name(`.
fn expression_calls(
    source: &str,
    tokens: &[Token],
    decls: &Decls,
    out: &mut Vec<CallSite>,
    facts: &mut Facts,
) {
    let Facts { dynamic, blockers } = facts;
    let toks: Vec<&Token> = tokens
        .iter()
        .take_while(|t| t.kind != Kind::Eof)
        .filter(|t| t.kind != Kind::Comment)
        .collect();
    let class = !decls.methods.is_empty();
    for i in 0..toks.len() {
        let t = toks[i];
        let next = toks.get(i + 1).map(|n| n.kind);
        let prev = i.checked_sub(1).map(|p| toks[p].kind);
        // The colon of `h:name`, with no space: a block header's colon has one.
        let attr = prev == Some(Kind::Colon) && toks[i - 1].end == t.start;
        let span = Span {
            start: t.start,
            end: t.end,
        };
        let unknown = |reason| CallSite {
            at: span,
            kind: CallKind::Call,
            target: CallTarget::Unknown { name: None, reason },
        };
        match t.kind {
            Kind::DynamicFunction | Kind::DynamicInvoke if next == Some(Kind::LeftParen) => {
                dynamic.dynamic_invoke |= t.kind == Kind::DynamicInvoke;
                if t.kind == Kind::DynamicFunction {
                    dynamic.dynamic_function = true;
                    blockers.push(Blocker {
                        at: span,
                        cause: Cause::DynamicFunction,
                    });
                    dynamic.dynamic_function_computed |= !names_one_string(source, &toks[i + 2..]);
                }
                out.push(unknown(UnknownCall::Dynamic));
                continue;
            }
            Kind::DynamicNew => {
                dynamic.dynamic_new = true;
                out.push(unknown(UnknownCall::Dynamic));
                continue;
            }
            Kind::Create if next == Some(Kind::Call) => {
                // A CALL object runs a program or a method by a computed name.
                dynamic.run_value = true;
                dynamic.dynamic_invoke = true;
                blockers.push(Blocker {
                    at: Span {
                        start: t.start,
                        end: toks[i + 1].end,
                    },
                    cause: Cause::CreateCall,
                });
            }
            _ => {}
        }
        if t.kind != Kind::StringLiteral {
            let word = text(source, t);
            if next == Some(Kind::LeftParen) && attr && is_member_reflection(word) {
                dynamic.reflection = true;
                dynamic.member_reflection = true;
            }
            if next == Some(Kind::LeftParen) && attr && is_class_reflection(word) {
                dynamic.reflection = true;
            }
            if next == Some(Kind::LeftParen)
                && attr
                && (same(word, "Subscribe") || same(word, "Unsubscribe"))
            {
                note_subscribe(source, &toks, i + 2, dynamic);
            }
            if word.len() >= "dynamic-prop".len()
                && word.is_char_boundary("dynamic-prop".len())
                && word[.."dynamic-prop".len()].eq_ignore_ascii_case("dynamic-prop")
                && next == Some(Kind::LeftParen)
            {
                dynamic.dynamic_property = true;
            }
        }
        if next != Some(Kind::LeftParen) || t.kind == Kind::StringLiteral {
            continue;
        }
        let adjacent = toks[i + 1].start == t.end;
        if attr && i >= 2 {
            // `x:name(`: a method of a handle or of an object.
            if toks[i - 1].end != t.start {
                continue;
            }
            let name = text(source, t);
            match receiver(source, &toks, i - 1, decls) {
                Receiver::Handle => {}
                Receiver::This if decls.methods.contains(&CaselessName(name)) => {
                    out.push(CallSite {
                        at: span,
                        kind: CallKind::Call,
                        target: CallTarget::Method(name.to_string()),
                    });
                }
                Receiver::This | Receiver::Object => out.push(CallSite {
                    at: span,
                    kind: CallKind::Call,
                    target: CallTarget::Unknown {
                        name: Some(name.to_string()),
                        reason: UnknownCall::Method,
                    },
                }),
            }
            continue;
        }
        let qualified = i > 0
            && toks[i - 1].end == t.start
            && matches!(prev, Some(Kind::Period | Kind::DoubleColon));
        if prev == Some(Kind::Function) || qualified || decls.definitions.contains(&{ t.start }) {
            continue;
        }
        if !adjacent && t.kind != Kind::Identifier {
            continue;
        }
        let name = text(source, t);
        if t.kind == Kind::Identifier && same(name, "super") {
            out.push(unknown(UnknownCall::Super));
        } else if decls.function_names.contains(&CaselessName(name)) {
            out.push(CallSite {
                at: span,
                kind: CallKind::Call,
                target: CallTarget::Function(name.to_string()),
            });
        } else if let Some(sup) = decls.delegated.get(&CaselessName(name)) {
            out.push(CallSite {
                at: span,
                kind: CallKind::Call,
                target: CallTarget::Unknown {
                    name: Some(name.to_string()),
                    reason: if *sup {
                        UnknownCall::Super
                    } else {
                        UnknownCall::Handle
                    },
                },
            });
        } else if class && decls.methods.contains(&CaselessName(name)) {
            out.push(CallSite {
                at: span,
                kind: CallKind::Call,
                target: CallTarget::Method(name.to_string()),
            });
        }
    }
}

/// Visit every statement, nested bodies included, in source order.
fn walk(stmts: StmtList, pools: &AstPools, f: &mut impl FnMut(&Statement)) {
    for s in pools.stmt_iter(stmts) {
        walk_one(s, pools, f);
    }
}

/// The statements of a trigger's block.
fn walk_action(action: &OnAction, pools: &AstPools, f: &mut impl FnMut(&Statement)) {
    if let OnAction::Block(body) = action {
        walk_one(pools.stmt(*body), pools, f);
    }
}

fn walk_one(s: &Statement, pools: &AstPools, f: &mut impl FnMut(&Statement)) {
    f(s);
    match &s.kind {
        StatementKind::Procedure { body, .. }
        | StatementKind::Function { body, .. }
        | StatementKind::Class { body, .. }
        | StatementKind::Interface { body, .. }
        | StatementKind::Destructor { body }
        | StatementKind::Finally { body }
        | StatementKind::Catch { body, .. }
        | StatementKind::Block(body)
        | StatementKind::VariableDeclarationList(body)
        | StatementKind::Method { body, .. }
        | StatementKind::Constructor { body, .. }
        | StatementKind::Do { body, .. }
        | StatementKind::Repeat { body, .. }
        | StatementKind::ForEach { body, .. } => walk(*body, pools, f),
        StatementKind::Property(def) => {
            for body in [&def.get_body, &def.set_body].into_iter().flatten() {
                walk(*body, pools, f);
            }
        }
        StatementKind::If {
            then_branch,
            else_branch,
            ..
        } => {
            walk_one(pools.stmt(*then_branch), pools, f);
            if let Some(e) = else_branch {
                walk_one(pools.stmt(*e), pools, f);
            }
        }
        StatementKind::Case {
            when_branches,
            otherwise,
            ..
        } => {
            for wb in when_branches {
                walk(wb.body, pools, f);
            }
            if let Some(o) = otherwise {
                walk(*o, pools, f);
            }
        }
        StatementKind::Label { body, .. } => walk_one(pools.stmt(*body), pools, f),
        StatementKind::Create {
            target: CreateTarget::Handle(create),
            ..
        } => {
            for trigger in &create.triggers {
                walk_action(&trigger.action, pools, f);
            }
        }
        StatementKind::On {
            kind: OnKind::UiEvent { action, .. } | OnKind::DbEvent { action, .. },
        } => walk_action(action, pools, f),
        StatementKind::PreprocIf(pif) => {
            walk(pif.then_branch, pools, f);
            for (_, b) in &pif.elseif_branches {
                walk(*b, pools, f);
            }
            if let Some(b) = &pif.else_branch {
                walk(*b, pools, f);
            }
        }
        _ => {}
    }
}

/// What the run index answers for a program name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProgramAnswer {
    Found(IndexedFileId),
    Unknown(UnknownCall),
}

/// Resolve a program a `RUN` names over the search path, through the run
/// index. The index memoizes the answer, so asking again is cheap.
pub fn resolve_program(index: &dyn WorkspaceIndex, name: &str) -> ProgramAnswer {
    match index.program(&IndexName::new(name)) {
        IndexAnswer::Found(file) => ProgramAnswer::Found(file),
        IndexAnswer::NotFound => ProgramAnswer::Unknown(UnknownCall::NotFound),
        IndexAnswer::Unusable => ProgramAnswer::Unknown(UnknownCall::Unusable),
        IndexAnswer::Unknowable => ProgramAnswer::Unknown(UnknownCall::Ambiguous),
    }
}

/// An edge of a [`CallGraph`]: a routine, or Unknown with the reason.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Callee {
    Node(u32),
    Unknown(UnknownCall),
}

/// The resolved calls between routines (nodes `0..n`, numbered by the
/// caller), bounded by [`MAX_EDGES`].
#[derive(Debug, Clone, Default)]
pub struct CallGraph {
    edges: Vec<Vec<Callee>>,
    count: usize,
    truncated: bool,
}

impl CallGraph {
    /// A graph of `nodes` routines and no edges.
    pub fn new(nodes: usize) -> Self {
        CallGraph {
            edges: vec![Vec::new(); nodes],
            count: 0,
            truncated: false,
        }
    }

    /// The number of routines.
    pub fn len(&self) -> usize {
        self.edges.len()
    }

    /// Whether the graph has no routine.
    pub fn is_empty(&self) -> bool {
        self.edges.is_empty()
    }

    /// Add a call from `from`. Returns `false`, and marks the graph
    /// truncated, past [`MAX_EDGES`].
    pub fn add(&mut self, from: u32, to: Callee) -> bool {
        if self.count >= MAX_EDGES {
            self.truncated = true;
            return false;
        }
        let list = &mut self.edges[from as usize];
        if !list.contains(&to) {
            list.push(to);
            self.count += 1;
        }
        true
    }

    /// The calls of one routine, in the order added.
    pub fn callees(&self, node: u32) -> &[Callee] {
        &self.edges[node as usize]
    }

    /// Whether edges were dropped.
    pub fn truncated(&self) -> bool {
        self.truncated
    }

    /// The strongly connected components, callees before callers: every
    /// component comes after the components it calls into.
    pub fn components(&self) -> Vec<Vec<u32>> {
        // Tarjan's algorithm, iterative.
        let n = self.edges.len();
        const NONE: u32 = u32::MAX;
        let mut index = vec![NONE; n];
        let mut low = vec![0u32; n];
        let mut on_stack = vec![false; n];
        let mut stack: Vec<u32> = Vec::new();
        let mut out: Vec<Vec<u32>> = Vec::new();
        let mut next = 0u32;
        let mut frames: Vec<(u32, usize)> = Vec::new();
        for root in 0..n as u32 {
            if index[root as usize] != NONE {
                continue;
            }
            frames.push((root, 0));
            index[root as usize] = next;
            low[root as usize] = next;
            next += 1;
            stack.push(root);
            on_stack[root as usize] = true;
            while let Some(&mut (v, ref mut i)) = frames.last_mut() {
                let edges = &self.edges[v as usize];
                let mut descended = false;
                while *i < edges.len() {
                    let e = edges[*i];
                    *i += 1;
                    let Callee::Node(w) = e else {
                        continue;
                    };
                    if index[w as usize] == NONE {
                        index[w as usize] = next;
                        low[w as usize] = next;
                        next += 1;
                        stack.push(w);
                        on_stack[w as usize] = true;
                        frames.push((w, 0));
                        descended = true;
                        break;
                    } else if on_stack[w as usize] {
                        low[v as usize] = low[v as usize].min(index[w as usize]);
                    }
                }
                if descended {
                    continue;
                }
                frames.pop();
                if let Some(&(parent, _)) = frames.last() {
                    low[parent as usize] = low[parent as usize].min(low[v as usize]);
                }
                if low[v as usize] == index[v as usize] {
                    let mut comp = Vec::new();
                    while let Some(w) = stack.pop() {
                        on_stack[w as usize] = false;
                        comp.push(w);
                        if w == v {
                            break;
                        }
                    }
                    comp.sort_unstable();
                    out.push(comp);
                }
            }
        }
        out
    }
}
