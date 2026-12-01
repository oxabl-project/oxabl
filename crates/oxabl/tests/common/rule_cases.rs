//! The cases of the conditions, hit counts and log messages of breakpoints, which
//! `debug_rules_cli.rs` runs against the fake AVM and `debug_openedge.rs` runs against a real
//! one, with the same assertions: a fact that the fake states and the AVM does not give fails the
//! real run.
//!
//! The program is `tests/fixtures/debug/cond.p`: the procedure `visit` runs five times, for the
//! numbers 1 to 5 and the tags `a`, `B`, `c`, `b` and `e`, with a temp-table record of the same
//! number and an array item of 10 times the number. A case gets a launched session (the
//! `initialized` event has come) and a function that names a file of the project as the editor
//! writes it.

use serde_json::{Value, json};

use super::dap::Dap;
use super::variable_cases::{evaluate, reference_of, scopes, text, variables};

pub type Paths<'a> = &'a dyn Fn(&str) -> String;

pub const PROGRAM: &str = "cond.p";
/// `iLast = ipNum.` in `visit`, then the line of `iTotal = iTotal + ipNum.` and of `MESSAGE`.
pub const FIRST: u32 = 13;
pub const SECOND: u32 = 14;
pub const THIRD: u32 = 15;
/// `RUN visit (INPUT 1, INPUT "a").`
pub const FIRST_RUN: u32 = 22;
/// The program whose method `Counted:Peek` has a property with a counting getter.
pub const GETTER: &str = "getter.p";
/// `iAfter = 1.` in `getter.p`.
pub const GETTER_MAIN_LINE: u32 = 6;
/// `iSeen = 1.` in `Counted:Peek`.
pub const PEEK_LINE: u32 = 19;
/// The program whose method `Inc:Peek` holds the include `incbody.i`.
pub const INCLUDE: &str = "incl.p";

pub fn point(line: u32) -> Value {
    json!({"line": line})
}

pub fn with(line: u32, rule: Value) -> Value {
    let mut point = json!({"line": line});
    for (key, value) in rule.as_object().into_iter().flatten() {
        point[key] = value.clone();
    }
    point
}

/// The value of an expression in the newest frame, as the Variables view and a hover read it.
pub fn value(dap: &mut Dap, expression: &str) -> String {
    scopes(dap, 1);
    text(&evaluate(dap, expression), "result")
}

/// The line of the newest frame.
pub fn line(dap: &mut Dap) -> u64 {
    dap.frames()[0].2
}

/// Runs on from the first stop (`configurationDone` is sent here) and notes each stop as the line
/// and the number of the visit, until the program ends.
pub fn stops(dap: &mut Dap) -> Vec<(u64, String)> {
    dap.ok("configurationDone", Value::Null);
    let mut seen = Vec::new();
    loop {
        let (name, body) = dap.event_of(&["stopped", "exited"]);
        if name == "exited" {
            return seen;
        }
        assert_eq!(body["reason"], "breakpoint", "{body}");
        let at = line(dap);
        seen.push((at, value(dap, "ipNum")));
        dap.ok("continue", json!({"threadId": 1}));
    }
}

fn pairs(list: &[(u64, &str)]) -> Vec<(u64, String)> {
    list.iter()
        .map(|(line, n)| (*line, (*n).to_string()))
        .collect()
}

fn all_verified(set: &Value) {
    for entry in set.as_array().expect("breakpoints") {
        assert_eq!(entry["verified"], true, "{set}");
    }
}

/// A condition stops where it holds, and the program runs on where it does not: the five visits
/// are all made.
pub fn a_condition_stops_only_where_it_holds(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints_with(
        &path(PROGRAM),
        vec![with(FIRST, json!({"condition": "ipNum = 3"}))],
    );
    all_verified(&set);
    assert_eq!(stops(dap), pairs(&[(13, "3")]));
    let out = dap.output("stdout");
    // Every visit ran, the skipped ones too.
    assert_eq!(out.matches("visited").count(), 5, "{out}");
    assert!(out.contains("cond done"), "{out}");
}

/// A condition reads a parameter, a field of the current record, an array item and a decimal, with
/// `AND`, `OR`, `NOT` and parentheses. Text is compared with no regard to case.
pub fn a_condition_reads_parameters_fields_items_and_decimals(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints_with(
        &path(PROGRAM),
        vec![
            with(FIRST, json!({"condition": "ipTag = \"b\""})),
            with(
                SECOND,
                json!({"condition": "ttItem.itemNum >= 4 AND NOT ipNum = 99"}),
            ),
            with(
                THIRD,
                json!({"condition": "aSlot[2] = 30 OR (dRate = 1.50 AND ipNum = 5)"}),
            ),
        ],
    );
    all_verified(&set);
    assert_eq!(
        stops(dap),
        pairs(&[
            (13, "2"),
            (15, "3"),
            (13, "4"),
            (14, "4"),
            (14, "5"),
            (15, "5")
        ])
    );
}

/// `= n`, `>= n` and `% n` count the hits of each breakpoint.
pub fn a_hit_count_stops_on_the_hits_that_it_names(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints_with(
        &path(PROGRAM),
        vec![
            with(FIRST, json!({"hitCondition": "= 2"})),
            with(SECOND, json!({"hitCondition": ">= 4"})),
            with(THIRD, json!({"hitCondition": "% 2"})),
        ],
    );
    all_verified(&set);
    assert_eq!(
        stops(dap),
        pairs(&[(13, "2"), (15, "2"), (14, "4"), (15, "4"), (14, "5")])
    );
}

/// A hit counts only when the condition holds.
pub fn a_hit_count_counts_only_the_hits_that_pass_the_condition(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints_with(
        &path(PROGRAM),
        vec![
            with(
                FIRST,
                json!({"condition": "ipTag = \"b\"", "hitCondition": "= 2"}),
            ),
            with(
                SECOND,
                json!({"condition": "ipNum > 2", "hitCondition": "= 2"}),
            ),
        ],
    );
    all_verified(&set);
    assert_eq!(stops(dap), pairs(&[(13, "4"), (14, "4")]));
}

/// The unknown value: `x = ?` holds for an unknown value, and an order with `?` is unknown, which
/// does not stop.
pub fn the_unknown_value_in_a_condition(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints_with(
        &path(PROGRAM),
        vec![
            with(FIRST, json!({"condition": "iNone = ?"})),
            with(SECOND, json!({"condition": "iNone > 1 OR iNone < 1"})),
            with(THIRD, json!({"condition": "iNone <> ?"})),
        ],
    );
    all_verified(&set);
    assert_eq!(
        stops(dap),
        pairs(&[(13, "1"), (13, "2"), (13, "3"), (13, "4"), (13, "5")])
    );
}

/// A logpoint writes its message with the values, to the debug console, with the file and the line
/// of the breakpoint, and never stops.
pub fn a_logpoint_writes_its_message_and_never_stops(dap: &mut Dap, path: Paths) {
    let file = path(PROGRAM);
    let set = dap.set_breakpoints_with(
        &file,
        vec![
            with(
                FIRST,
                json!({"logMessage": "visit {ipNum}/{ipTag} total={iTotal} item={ttItem.itemName} rate={dRate} none={iNone} \\{raw\\}"}),
            ),
            with(
                SECOND,
                json!({"logMessage": "big {ipNum}", "condition": "ipNum > 3", "hitCondition": "= 2"}),
            ),
        ],
    );
    all_verified(&set);
    assert_eq!(stops(dap), []);
    let logs = dap.output_events("console");
    let at = |wanted: u32| -> Vec<String> {
        logs.iter()
            .filter(|body| body["line"] == wanted && body["source"]["path"] == file.as_str())
            .map(|body| body["output"].as_str().unwrap_or("").to_string())
            .collect()
    };
    assert_eq!(
        at(FIRST),
        [
            "visit 1/a total=0 item=one rate=1.5 none=? {raw}\n",
            "visit 2/B total=1 item=two rate=1.5 none=? {raw}\n",
            "visit 3/c total=3 item=three rate=1.5 none=? {raw}\n",
            "visit 4/b total=6 item=four rate=1.5 none=? {raw}\n",
            "visit 5/e total=10 item=five rate=1.5 none=? {raw}\n",
        ]
    );
    // The condition passes at 4 and 5, and the hit count takes the second of them.
    assert_eq!(at(SECOND), ["big 5\n"]);
}

/// A condition that cannot be read does not run on: it is not known to be false. The editor is
/// told why.
pub fn a_condition_that_cannot_be_read_stops_and_says_why(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints_with(
        &path(PROGRAM),
        vec![with(FIRST, json!({"condition": "noSuchName = 1"}))],
    );
    all_verified(&set);
    assert_eq!(stops(dap).len(), 5);
    let console = dap.output("console");
    assert!(console.contains("noSuchName"), "{console}");
    assert!(console.contains("was not evaluated"), "{console}");
    assert!(console.contains("the program stops"), "{console}");
}

/// A condition, a hit count or a message that the adapter does not read is not set: the breakpoint
/// says why, and the AVM is never asked for it.
pub fn a_text_that_is_not_read_is_not_set(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints_with(
        &path(PROGRAM),
        vec![
            with(FIRST, json!({"condition": "oObj:Prop = 1"})),
            with(SECOND, json!({"hitCondition": "3"})),
            with(THIRD, json!({"logMessage": "{DYNAMIC-FUNCTION(\"f\")}"})),
        ],
    );
    let entries = set.as_array().expect("breakpoints");
    for (entry, needle) in entries
        .iter()
        .zip(["condition", "hit count", "log message"])
    {
        assert_eq!(entry["verified"], false, "{set}");
        let message = text(entry, "message");
        assert!(message.contains(needle), "{message}");
    }
    // None of them was sent, so the program runs to its end.
    assert_eq!(stops(dap), []);
}

/// A step that lands on a breakpoint is shown whatever its rule says, and it counts no hit.
pub fn a_step_onto_a_breakpoint_with_a_rule_stops_and_counts_nothing(dap: &mut Dap, path: Paths) {
    let file = path(PROGRAM);
    dap.set_breakpoints_with(
        &file,
        vec![
            point(FIRST_RUN),
            with(FIRST, json!({"hitCondition": "= 2"})),
        ],
    );
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(line(dap), u64::from(FIRST_RUN));

    dap.ok("stepIn", json!({"threadId": 1}));
    dap.event("stopped");
    assert_eq!(dap.frames()[0].0, "visit");
    assert_eq!(line(dap), u64::from(FIRST));
    assert_eq!(value(dap, "ipNum"), "1");

    // The step counted no hit: the second visit is the first hit and the third is the second.
    dap.ok("continue", json!({"threadId": 1}));
    let (name, _) = dap.event_of(&["stopped", "exited"]);
    assert_eq!(name, "stopped");
    assert_eq!(value(dap, "ipNum"), "3");
    dap.ok("continue", json!({"threadId": 1}));
    assert_eq!(dap.event_of(&["stopped", "exited"]).0, "exited");
}

/// The count of a breakpoint goes on when the editor sets the breakpoints of the file again with
/// the same rule, and starts again when the rule changes.
pub fn a_hit_count_goes_on_when_the_set_is_sent_again_and_restarts_when_the_rule_changes(
    dap: &mut Dap,
    path: Paths,
) {
    let file = path(PROGRAM);
    dap.set_breakpoints_with(&file, vec![with(FIRST, json!({"hitCondition": ">= 3"}))]);
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(value(dap, "ipNum"), "3");

    // The same rule, and a new breakpoint beside it.
    dap.set_breakpoints_with(
        &file,
        vec![with(FIRST, json!({"hitCondition": ">= 3"})), point(THIRD)],
    );
    dap.ok("continue", json!({"threadId": 1}));
    dap.event("stopped");
    assert_eq!(
        (line(dap), value(dap, "ipNum")),
        (u64::from(THIRD), "3".to_string())
    );
    dap.ok("continue", json!({"threadId": 1}));
    dap.event("stopped");
    assert_eq!(
        (line(dap), value(dap, "ipNum")),
        (u64::from(FIRST), "4".to_string())
    );

    // Another rule: the count starts at 0, so the fifth visit is its first hit.
    dap.set_breakpoints_with(&file, vec![with(FIRST, json!({"hitCondition": ">= 2"}))]);
    dap.ok("continue", json!({"threadId": 1}));
    assert_eq!(dap.event_of(&["stopped", "exited"]).0, "exited");
}

/// Stopped at `getter.p` line 6 is not needed: this case launches nothing. A condition on the main
/// block reads the lists of a procedure frame, which run no getter: the first list of the method
/// that follows finds the count of the object at 0.
pub fn a_condition_in_a_procedure_frame_runs_no_getter(dap: &mut Dap, path: Paths) {
    dap.set_breakpoints_with(
        &path(GETTER),
        vec![with(GETTER_MAIN_LINE, json!({"condition": "iAfter = 0"}))],
    );
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(dap.frames()[0].0, "getter.p");
    assert_eq!(value(dap, "iAfter"), "0");

    // The method is in another file, which no listing has confirmed yet.
    dap.set_breakpoints_with(&path("Counted.cls"), vec![point(PEEK_LINE)]);
    dap.ok("continue", json!({"threadId": 1}));
    dap.event("stopped");
    assert_eq!(dap.frames()[0].0, "Counted:Peek");
    let first = scopes(dap, 1);
    let members = variables(dap, reference_of(&first, "THIS-OBJECT"));
    let find = |name: &str| -> String {
        members
            .iter()
            .find(|member| member["name"] == name)
            .map(|member| text(member, "value"))
            .unwrap_or_else(|| panic!("no member {name}"))
    };
    assert_eq!(find("Runs"), "0");
    assert_eq!(find("Hits"), "1");
}

/// A stop in a method that holds an include is in a frame that the AVM lists with the getter of
/// each property, and the AVM does not say where the breakpoint of such an include is. The rule is
/// not applied: the stop is shown with a note, and the getter has run no more than the person's
/// own list runs it.
pub fn a_rule_in_the_include_of_a_method_is_not_applied_and_runs_no_getter(
    dap: &mut Dap,
    path: Paths,
) {
    dap.set_breakpoints_with(
        &path("incbody.i"),
        vec![with(1, json!({"condition": "iSeen = 0"}))],
    );
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(dap.frames()[0].0, "Inc:Peek");
    let console = dap.output("console");
    assert!(console.contains("the rule is not applied"), "{console}");
    // The first list is the person's, and it finds the count at 0.
    let first = scopes(dap, 1);
    let members = variables(dap, reference_of(&first, "THIS-OBJECT"));
    let find = |name: &str| -> String {
        members
            .iter()
            .find(|member| member["name"] == name)
            .map(|member| text(member, "value"))
            .unwrap_or_else(|| panic!("no member {name}"))
    };
    assert_eq!(find("Runs"), "0");
    assert_eq!(find("Hits"), "1");
}

/// A condition or a message that reads a value is refused in a class file when it is set. A hit
/// count and a message with no value are set.
pub fn a_value_is_not_read_in_a_class_file(dap: &mut Dap, path: Paths) {
    let class = path("Counted.cls");
    let refused = dap.set_breakpoints_with(
        &class,
        vec![with(PEEK_LINE, json!({"condition": "iSeen = 1"}))],
    );
    assert_eq!(refused[0]["verified"], false, "{refused}");
    let message = text(&refused[0], "message");
    assert!(message.contains("class file"), "{message}");
    assert!(message.contains("getter"), "{message}");
    let refused = dap.set_breakpoints_with(
        &class,
        vec![with(PEEK_LINE, json!({"logMessage": "iSeen is {iSeen}"}))],
    );
    assert!(
        text(&refused[0], "message").contains("class file"),
        "{refused}"
    );

    // A hit count reads nothing, and so does a message of plain text.
    let set = dap.set_breakpoints_with(
        &class,
        vec![with(
            PEEK_LINE,
            json!({"hitCondition": "= 1", "logMessage": "in Peek"}),
        )],
    );
    assert_eq!(set[0]["verified"], false, "{set}");
    assert!(text(&set[0], "message").contains("Not confirmed"), "{set}");
    assert_eq!(stops(dap), []);
    assert!(dap.output("console").contains("in Peek"));
}
