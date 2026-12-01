//! The cases of the variables of a stopped program, which run against the fake AVM
//! (`debug_variables_cli.rs`) and against a real one (`debug_openedge.rs`) with the same
//! assertions: a fact that the fake states and the AVM does not give fails the real run. Each case
//! starts with the program stopped where it says; the callers launch and stop.
//!
//! The program is `tests/fixtures/debug/values.p` with `Holder.cls` and `HolderBase.cls`.

use serde_json::{Value, json};

use super::dap::{Dap, frame};

pub const VALUES: &str = "values.p";
/// The line of `RUN sub1`: the variables of the main block, before `iCount = iCount + 1`.
pub const RUN_SUB1_LINE: u32 = 37;
/// The line after `iCount = iCount + 1`.
pub const AFTER_COUNT_LINE: u32 = 39;
/// `iLocal = 7.` in `sub1`.
pub const IN_SUB1_LINE: u32 = 22;
/// `cOut = pPrefix + Memo.` in `Holder:Describe`.
pub const IN_DESCRIBE_LINE: u32 = 15;
/// `iSeen = 1.` in `sub2`, which has a table parameter.
pub const IN_SUB2_LINE: u32 = 45;
/// The program with the object whose property counts the runs of its getter, and the handle.
pub const GETTER: &str = "getter.p";
/// `iAfter = 1.` in `getter.p`, after the object and the persistent procedure exist.
pub const GETTER_LINE: u32 = 6;
/// `iSeen = 1.` in `Counted:Peek`.
pub const IN_PEEK_LINE: u32 = 19;
/// The program whose method `Inc:Peek` holds the include `incbody.i`.
pub const INCLUDE: &str = "incl.p";
/// The program that has a dataset, and whose method `ShareB:Probe` has a property named like it.
pub const SHARE: &str = "share.p";
/// `iSum = 1.` in `share.p`, before the call of `ShareB:Probe`.
pub const SHARE_LINE: u32 = 7;

/// The program whose variables the tests set, with `Setter.cls`.
pub const SETVALS: &str = "setvals.p";
/// `iAfter = iNum + 1.` in `setvals.p`: the variables of the main block, before the call.
pub const SET_MAIN_LINE: u32 = 36;
/// `iLoc = 5.` in `sub` of `setvals.p`.
pub const SET_SUB_LINE: u32 = 19;
/// `iSeen = 1.` in `Setter:Look`.
pub const SET_LOOK_LINE: u32 = 12;
/// `RETURN Prop.` in `Setter:Shadow`, whose local `Prop` has the name of a property.
pub const SET_SHADOW_LINE: u32 = 20;
/// The program with an object of `SetDerived`, whose property `Tag` has the name of a private
/// variable of its base class `SetBase`.
pub const HIDE: &str = "sethide.p";
/// `RETURN Tag.` in `SetBase:Show`.
pub const HIDE_LINE: u32 = 6;
/// The program with an object of `ReadDerived`, whose properties `aTag` (an array) and `oTag` (an
/// object) have the names of private variables of its base class `ReadBase`, and whose getters
/// count in `Gets`.
pub const READ_HIDE: &str = "readhide.p";
/// `MESSAGE` in `ReadBase:Show`.
pub const READ_HIDE_LINE: u32 = 10;
/// The program whose method `ReadShadow:Shadow` has a local array with the name of an array
/// property of the object.
pub const READ_SHADOW: &str = "readlocal.p";
/// `MESSAGE` in `ReadShadow:Shadow`.
pub const READ_SHADOW_LINE: u32 = 13;

/// The program whose procedure `inner` has a local `iX` with the name of a variable of the
/// program.
pub const SHARE_LOCAL: &str = "shadow.p";
/// `iX = iX + 0.` in `inner` of `shadow.p`.
pub const SHARE_LOCAL_LINE: u32 = 4;
/// The program whose procedure `inner` has a parameter and an array parameter with the names of
/// a variable and an array of the program.
pub const SHARE_PARAM: &str = "shareparam.p";
/// `iP = iP + 0.` in `inner` of `shareparam.p`.
pub const SHARE_PARAM_LINE: u32 = 7;
/// The program whose method `Counted:Peek` has a local `iSeen` with the name of a variable of the
/// program, and whose display of `iSeen` the fake AVM leaves unanswered.
pub const UNREAD: &str = "unread.p";

/// The program whose method `ShadowSet:Outer` has a local `iVal` with the name of a member of the
/// object, and calls `ShadowSet:Inner`, which sets the member.
pub const SHADOW_SET: &str = "shadowset.p";
/// `iVal = 1.` in `ShadowSet:Inner`.
pub const SHADOW_SET_LINE: u32 = 18;

pub fn scopes(dap: &mut Dap, frame_id: u64) -> Vec<Value> {
    let body = dap.ok("scopes", json!({"frameId": frame_id}));
    body["scopes"].as_array().expect("scopes").clone()
}

pub fn scope_names(scopes: &[Value]) -> Vec<&str> {
    scopes
        .iter()
        .map(|scope| scope["name"].as_str().unwrap_or(""))
        .collect()
}

pub fn reference_of(scopes: &[Value], name: &str) -> i64 {
    scopes
        .iter()
        .find(|scope| scope["name"] == name)
        .and_then(|scope| scope["variablesReference"].as_i64())
        .unwrap_or_else(|| panic!("no scope {name} in {scopes:?}"))
}

pub fn variables_with(dap: &mut Dap, reference: i64, extra: Value) -> Vec<Value> {
    let mut arguments = json!({"variablesReference": reference});
    for (key, value) in extra.as_object().into_iter().flatten() {
        arguments[key] = value.clone();
    }
    let body = dap.ok("variables", arguments);
    body["variables"].as_array().expect("variables").clone()
}

pub fn variables(dap: &mut Dap, reference: i64) -> Vec<Value> {
    variables_with(dap, reference, json!({}))
}

pub fn named<'a>(list: &'a [Value], name: &str) -> &'a Value {
    list.iter()
        .find(|variable| variable["name"] == name)
        .unwrap_or_else(|| panic!("no variable {name} in {list:?}"))
}

pub fn text(value: &Value, key: &str) -> String {
    value[key].as_str().unwrap_or("").to_string()
}

pub fn reference(value: &Value) -> i64 {
    value["variablesReference"].as_i64().unwrap_or(-1)
}

pub fn read_only(variable: &Value) -> bool {
    variable["presentationHint"]["attributes"]
        .as_array()
        .is_some_and(|attributes| attributes.contains(&json!("readOnly")))
}

/// Reads the lists of the newest frame, as the editor's Variables view does at each stop. A hover
/// answers from the lists of this stop and never reads them itself.
pub fn open_frame(dap: &mut Dap) {
    scopes(dap, 1);
}

pub fn evaluate(dap: &mut Dap, expression: &str) -> Value {
    dap.ok(
        "evaluate",
        json!({"expression": expression, "context": "hover"}),
    )
}

/// Stopped at `values.p` line 37.
pub fn main_block(dap: &mut Dap) {
    let scopes = scopes(dap, 1);
    // No parameters and no object: those scopes are left out when they are empty.
    assert_eq!(
        scope_names(&scopes),
        ["Locals", "Buffers", "Temp-tables", "Datasets"]
    );
    let locals = variables(dap, reference_of(&scopes, "Locals"));
    let count = named(&locals, "iCount");
    assert_eq!(text(count, "value"), "1");
    assert_eq!(text(count, "type"), "INTEGER");
    assert_eq!(text(count, "evaluateName"), "iCount");
    assert_eq!(reference(count), 0);
    assert_eq!(text(named(&locals, "cText"), "value"), "\"alpha;beta\"");
    assert_eq!(text(named(&locals, "lFlag"), "value"), "yes");
    assert_eq!(text(named(&locals, "dRate"), "value"), "2.5");
    let array = named(&locals, "aInt");
    assert_eq!(text(array, "type"), "INTEGER[3]");
    assert_eq!(array["indexedVariables"], 3);
    assert!(reference(array) > 0);
    assert!(read_only(array));
    let object = named(&locals, "oHolder");
    assert!(text(object, "value").starts_with("Holder (id "), "{object}");
    assert_eq!(text(object, "type"), "Holder");
    assert!(reference(object) > 0);
}

/// Stopped at `values.p` line 37.
pub fn array_paging(dap: &mut Dap) {
    let scopes = scopes(dap, 1);
    let locals = variables(dap, reference_of(&scopes, "Locals"));
    let small = reference(named(&locals, "aInt"));
    let items = variables_with(dap, small, json!({"filter": "indexed"}));
    let shown: Vec<(String, String)> = items
        .iter()
        .map(|item| (text(item, "name"), text(item, "value")))
        .collect();
    assert_eq!(
        shown,
        [("[1]", "10"), ("[2]", "20"), ("[3]", "0")].map(|(a, b)| (a.to_string(), b.to_string()))
    );
    assert_eq!(text(&items[1], "evaluateName"), "aInt[2]");

    let page = variables_with(dap, small, json!({"start": 1, "count": 1}));
    assert_eq!(page.len(), 1);
    assert_eq!(text(&page[0], "name"), "[2]");

    let big = named(&locals, "aBig");
    assert_eq!(big["indexedVariables"], 1500);
    let middle = variables_with(
        dap,
        reference(big),
        json!({"filter": "indexed", "start": 100, "count": 5}),
    );
    let names: Vec<String> = middle.iter().map(|item| text(item, "name")).collect();
    assert_eq!(names, ["[101]", "[102]", "[103]", "[104]", "[105]"]);
    // A scope has no indexed children, and an array has no named ones.
    assert!(
        variables_with(
            dap,
            reference_of(&scopes, "Locals"),
            json!({"filter": "indexed"})
        )
        .is_empty()
    );
    // The array has no named children.
    assert!(variables_with(dap, reference(big), json!({"filter": "named"})).is_empty());

    // No count: the response holds 1000 variables and says how many it left out.
    let all = variables(dap, reference(big));
    assert_eq!(all.len(), 1001, "1000 items and the sign of the rest");
    assert_eq!(text(&all[1000], "name"), "…");
    assert!(text(&all[1000], "value").starts_with("500 more"));
    // A client that asks for a count is not given the sign.
    let counted = variables_with(dap, reference(big), json!({"start": 1400, "count": 500}));
    assert_eq!(counted.len(), 100);
    // A count over the bound is cut to it, and the response says so: a client that asked for
    // 5000 would otherwise believe that it has them.
    let wide = variables_with(dap, reference(big), json!({"count": 5000}));
    assert_eq!(wide.len(), 1001, "1000 items and the sign of the rest");
    assert_eq!(text(&wide[1000], "name"), "…");
}

/// Stopped at `values.p` line 37.
pub fn tables_and_buffers(dap: &mut Dap) {
    let scopes = scopes(dap, 1);
    let tables = variables(dap, reference_of(&scopes, "Temp-tables"));
    assert_eq!(tables.len(), 1);
    assert_eq!(text(&tables[0], "name"), "ttOrder");
    let fields = variables(dap, reference(&tables[0]));
    assert_eq!(text(named(&fields, "ordNum"), "value"), "2");
    assert_eq!(text(named(&fields, "ordName"), "value"), "\"second\"");
    assert_eq!(text(named(&fields, "ordAmt"), "value"), "20.25");
    assert_eq!(text(named(&fields, "ordAmt"), "type"), "DECIMAL");
    assert_eq!(
        text(named(&fields, "ordName"), "evaluateName"),
        "ttOrder.ordName"
    );

    let buffers = variables(dap, reference_of(&scopes, "Buffers"));
    let kinds: Vec<(String, String)> = buffers
        .iter()
        .map(|buffer| (text(buffer, "name"), text(buffer, "value")))
        .collect();
    assert_eq!(
        kinds,
        [
            ("ttOrder", "IMPLICIT TEMP-TABLE"),
            ("bOrder", "EXPLICIT TEMP-TABLE (for ttOrder)")
        ]
        .map(|(a, b)| (a.to_string(), b.to_string()))
    );
    // A buffer that has no record shows no value, and its fields are read-only.
    let explicit = variables(dap, reference(named(&buffers, "bOrder")));
    assert_eq!(
        text(named(&explicit, "ordNum"), "value"),
        "** Unavailable **"
    );
    assert!(read_only(named(&explicit, "ordNum")));
}

/// Stopped at `values.p` line 37.
pub fn dataset(dap: &mut Dap) {
    let scopes = scopes(dap, 1);
    let datasets = variables(dap, reference_of(&scopes, "Datasets"));
    assert_eq!(text(&datasets[0], "name"), "dsOrder");
    assert_eq!(text(&datasets[0], "value"), "DATASET");
    let attributes = variables(dap, reference(&datasets[0]));
    assert_eq!(text(named(&attributes, "NUM-BUFFERS"), "value"), "1");
    assert_eq!(text(named(&attributes, "NUM-RELATIONS"), "value"), "0");
}

/// Stopped at `values.p` line 37.
pub fn object_hierarchy(dap: &mut Dap) {
    let scopes = scopes(dap, 1);
    let locals = variables(dap, reference_of(&scopes, "Locals"));
    let holder = variables(dap, reference(named(&locals, "oHolder")));
    // The members that Holder declares, then the base class.
    assert_eq!(text(named(&holder, "Tag"), "value"), "\"tag\"");
    assert_eq!(text(named(&holder, "Tag"), "evaluateName"), "oHolder:Tag");
    let sizes = named(&holder, "Sizes");
    assert_eq!(text(sizes, "type"), "INTEGER[2]");
    let items = variables(dap, reference(sizes));
    assert_eq!(
        items
            .iter()
            .map(|item| text(item, "value"))
            .collect::<Vec<_>>(),
        ["11", "22"]
    );
    assert_eq!(text(&items[0], "evaluateName"), "oHolder:Sizes[1]");
    let inner = named(&holder, "Inner");
    assert!(text(inner, "value").starts_with("HolderBase (id "));
    let inner_members = variables(dap, reference(inner));
    assert_eq!(text(named(&inner_members, "Memo"), "value"), "\"nested\"");
    assert_eq!(
        text(named(&inner_members, "Memo"), "evaluateName"),
        "oHolder:Inner:Memo"
    );

    let base = named(&holder, "<base>");
    assert_eq!(text(base, "value"), "HolderBase");
    assert_eq!(base["presentationHint"]["kind"], "baseClass");
    let base_members = variables(dap, reference(base));
    assert_eq!(text(named(&base_members, "Memo"), "value"), "\"holder\"");
    assert_eq!(
        named(&base_members, "Memo")["presentationHint"]["kind"],
        "property"
    );
    let shared = named(&base_members, "iShared");
    assert_eq!(shared["presentationHint"]["visibility"], "protected");
    let secret = named(&base_members, "cSecret");
    assert_eq!(secret["presentationHint"]["visibility"], "private");
    // The class that every class has is the last one.
    let root = variables(dap, reference(named(&base_members, "<base>")));
    assert!(root.iter().any(|member| member["name"] == "Next-Sibling"));
    assert!(root.iter().all(|member| member["name"] != "<base>"));
}

/// Stopped in `sub1` of `values.p`, line 22.
pub fn procedure_parameters(dap: &mut Dap) {
    let scopes = scopes(dap, 1);
    assert_eq!(
        scope_names(&scopes),
        ["Parameters", "Locals", "Buffers", "Temp-tables", "Datasets"]
    );
    let parameters = variables(dap, reference_of(&scopes, "Parameters"));
    assert_eq!(
        text(named(&parameters, "ipName"), "type"),
        "INPUT CHARACTER"
    );
    assert_eq!(text(named(&parameters, "ipName"), "value"), "\"abc\"");
    assert_eq!(text(named(&parameters, "opNum"), "type"), "OUTPUT INTEGER");
    let locals = variables(dap, reference_of(&scopes, "Locals"));
    assert_eq!(text(named(&locals, "iLocal"), "value"), "7");
    // The variables of the program are seen from the procedure too.
    assert_eq!(text(named(&locals, "iCount"), "value"), "1");
}

/// Stopped at `values.p` line 37.
pub fn evaluate_references(dap: &mut Dap) {
    open_frame(dap);
    assert_eq!(text(&evaluate(dap, "iCount"), "result"), "1");
    assert_eq!(text(&evaluate(dap, "  cText "), "result"), "\"alpha;beta\"");
    assert_eq!(text(&evaluate(dap, "aInt[2]"), "result"), "20");
    assert_eq!(
        text(&evaluate(dap, "ttOrder.ordName"), "result"),
        "\"second\""
    );
    assert_eq!(text(&evaluate(dap, "dsOrder:NUM-BUFFERS"), "result"), "1");

    // A member of an object is read once the Variables view has shown it as a variable of its
    // class: the AVM does not say which member is a property, and it runs the getter of a
    // property whenever it reads one.
    let before = dap.request("evaluate", json!({"expression": "oHolder:Tag"}));
    assert_eq!(before["success"], false, "{before}");
    let scopes = scopes(dap, 1);
    let locals = variables(dap, reference_of(&scopes, "Locals"));
    let holder = variables(dap, reference(named(&locals, "oHolder")));
    let inner = variables(dap, reference(named(&holder, "Inner")));
    assert_eq!(text(named(&inner, "Memo"), "value"), "\"nested\"");
    assert_eq!(text(&evaluate(dap, "oHolder:Tag"), "result"), "\"tag\"");
    assert_eq!(text(&evaluate(dap, "OHOLDER:tag"), "result"), "\"tag\"");
    // `Memo` is a property of the class that the view lists, so it is not read by the path.
    let property = dap.request("evaluate", json!({"expression": "oHolder:Inner:Memo"}));
    assert_eq!(property["success"], false, "{property}");

    // A name that holds an array or an object opens, with its type.
    let array = evaluate(dap, "aInt");
    assert_eq!(text(&array, "type"), "INTEGER[3]");
    assert_eq!(array["indexedVariables"], 3);
    let items = variables(dap, reference(&array));
    assert_eq!(text(&items[1], "value"), "20");
    // A hover shows the children of a value at once, and for an object that runs its getters: so
    // the object of a hover has no reference. A watch shows it collapsed.
    let hovered = evaluate(dap, "oHolder:Inner");
    assert!(text(&hovered, "result").starts_with("HolderBase (id "));
    assert_eq!(reference(&hovered), 0, "{hovered}");
    let object = dap.ok(
        "evaluate",
        json!({"expression": "oHolder:Inner", "context": "watch"}),
    );
    assert!(reference(&object) > 0, "{object}");
    let members = variables(dap, reference(&object));
    assert_eq!(text(named(&members, "Memo"), "value"), "\"nested\"");

    // A reference that has no value is an error with a reason, not an empty result.
    let nothing = dap.request("evaluate", json!({"expression": "ttOrder.noSuchField"}));
    assert_eq!(nothing["success"], false);
    assert!(text(&nothing, "message").contains("no value"), "{nothing}");
}

/// Stopped in `Holder:Describe`, line 15, with `values.p` below it.
pub fn method_frames(dap: &mut Dap) {
    assert_eq!(dap.frames()[0].0, "Holder:Describe");
    let top = scopes(dap, 1);
    assert_eq!(scope_names(&top), ["Parameters", "Locals", "THIS-OBJECT"]);
    let parameters = variables(dap, reference_of(&top, "Parameters"));
    assert_eq!(text(named(&parameters, "pPrefix"), "value"), "\"pre-\"");
    let locals = variables(dap, reference_of(&top, "Locals"));
    assert_eq!(locals.len(), 1, "the members of the object are not locals");
    assert_eq!(text(&locals[0], "name"), "cOut");
    let members = variables(dap, reference_of(&top, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Memo"), "value"), "\"holder\"");
    // The name is the plain one: the AVM reads `THIS-OBJECT:Memo` in the class of the object.
    assert_eq!(text(named(&members, "Memo"), "evaluateName"), "Memo");
    assert_eq!(text(named(&members, "Tag"), "value"), "\"tag\"");
    assert!(
        members
            .iter()
            .all(|member| member["name"] != "Next-Sibling")
    );
    // An array member of the object opens through THIS-OBJECT.
    let sizes = variables(dap, reference(named(&members, "Sizes")));
    assert_eq!(text(&sizes[1], "value"), "22");

    // The caller is frame 2: its own program variables, and not the members of the object.
    let caller = scopes(dap, 2);
    assert_eq!(scope_names(&caller)[0], "Locals");
    assert!(!scope_names(&caller).contains(&"THIS-OBJECT"));
    let caller_locals = variables(dap, reference_of(&caller, "Locals"));
    assert_eq!(text(named(&caller_locals, "iCount"), "value"), "1");
    // The newest frame is selected again: its scopes are those of the method, and so is a step.
    let again = scopes(dap, 1);
    assert_eq!(scope_names(&again), ["Parameters", "Locals", "THIS-OBJECT"]);
    assert_eq!(dap.step("next")["reason"], "step");
    assert_eq!(dap.frames()[0], frame("Holder:Describe", "Holder.cls", 16));
}

/// Stopped in `Holder:Describe`, line 15.
pub fn evaluate_in_frames(dap: &mut Dap) {
    open_frame(dap);
    for context in ["watch", "hover", "repl", "clipboard"] {
        let result = dap.ok(
            "evaluate",
            json!({"expression": "Memo", "frameId": 1, "context": context}),
        );
        assert_eq!(text(&result, "result"), "\"holder\"", "{context}");
    }
    let member = dap.ok(
        "evaluate",
        json!({"expression": "THIS-OBJECT:Tag", "frameId": 1}),
    );
    assert_eq!(text(&member, "result"), "\"tag\"");
    // A name of the caller is not seen from the method, and is from frame 2.
    let missing = dap.request("evaluate", json!({"expression": "iCount", "frameId": 1}));
    assert_eq!(missing["success"], false);
    let caller = dap.ok("evaluate", json!({"expression": "iCount", "frameId": 2}));
    assert_eq!(text(&caller, "result"), "1");
    assert_eq!(text(&caller, "type"), "INTEGER");
}

/// Stopped at `values.p` line 37. The messages that say why an expression is refused.
pub fn evaluate_refusals(dap: &mut Dap) {
    let refused = [
        "iCount = 5",
        "iCount + 1",
        "oHolder:Describe(\"x\")",
        "RUN sub1",
        "DYNAMIC-FUNCTION(\"f\")",
        "h:DELETE-ME()",
        "a;b",
        "\"text\"",
        "",
        "   ",
        // The AVM gives no value for an index that is a name.
        "aInt[iCount]",
    ];
    for expression in refused {
        let response = dap.request("evaluate", json!({"expression": expression}));
        assert_eq!(response["success"], false, "{expression:?}");
        let message = text(&response, "message");
        assert!(
            message.contains("can be evaluated") || message.contains("empty"),
            "{expression:?}: {message}"
        );
    }
    // The program is as it was.
    let value = dap.ok("evaluate", json!({"expression": "iCount"}));
    assert_eq!(text(&value, "result"), "1");
}

/// Stopped at `values.p` line 37: each different field is a watch that the AVM keeps for good, so
/// the adapter takes 64 and then refuses. An item of an array is read with `GET-ARRAY` and takes
/// none.
pub fn watch_bound(dap: &mut Dap) {
    open_frame(dap);
    for index in 1..=70 {
        let item = dap.ok("evaluate", json!({"expression": format!("aBig[{index}]")}));
        assert_eq!(text(&item, "result"), "0");
    }
    let mut refused = 0;
    for index in 1..=70 {
        let response = dap.request(
            "evaluate",
            json!({"expression": format!("ttOrder.ordNum[{index}]")}),
        );
        if response["success"] == false && text(&response, "message").contains("64 different") {
            refused += 1;
        }
    }
    assert_eq!(refused, 6, "64 of the 70 fields take a watch");
    // The same expression again costs no new watch.
    let again = dap.request("evaluate", json!({"expression": "ttOrder.ordNum[1]"}));
    assert!(!text(&again, "message").contains("64 different"), "{again}");
    // A name is still read after the limit.
    let name = dap.ok("evaluate", json!({"expression": "iCount"}));
    assert_eq!(text(&name, "result"), "1");
    // So is a dataset, whose attributes have a budget of their own.
    let scopes = scopes(dap, 1);
    let datasets = variables(dap, reference_of(&scopes, "Datasets"));
    let attributes = variables(dap, reference(&datasets[0]));
    assert_eq!(text(named(&attributes, "NUM-BUFFERS"), "value"), "1");
}

/// Stopped in `sub2`, whose parameter is a table.
pub fn table_parameter(dap: &mut Dap) {
    let scopes = scopes(dap, 1);
    let parameters = variables(dap, reference_of(&scopes, "Parameters"));
    let table = named(&parameters, "ttOrder");
    assert_eq!(text(table, "type"), "INPUT TABLE");
    assert!(read_only(table));
    // A table parameter opens as a buffer: the field names are those of the table.
    let fields = variables(dap, reference(table));
    let names: Vec<String> = fields.iter().map(|field| text(field, "name")).collect();
    assert_eq!(names, ["ordNum", "ordName", "ordAmt"]);
}

/// Stopped at `values.p` line 37. What the adapter does not send, and why: the AVM reads a watch
/// in the program, and the message names the reason.
pub fn evaluate_not_sent(dap: &mut Dap) {
    open_frame(dap);
    let cases = [
        // A name that is not in the lists has no value, and a keyword or a class name used to
        // take one of the watches that the AVM cannot remove.
        ("DEFINE", "not a variable, parameter"),
        ("Holder", "not a variable, parameter"),
        ("sub1", "not a variable, parameter"),
        ("noSuchName:Member", "not a variable, parameter"),
        // A path that starts at a class loads the class and runs its static code.
        ("Pkg.Stat:Prop", "static"),
        ("a.b.c", "static"),
        // A member of an object that the view has not shown as a variable may be a property or a
        // method: the AVM runs a getter for a property, and does not say which it is.
        ("oHolder:Describe", "variable of its class"),
        ("oHolder:Memo", "variable of its class"),
        ("THIS-OBJECT:Tag", "variable of its class"),
        // A field of something that is not a buffer of the frame.
        ("noBuffer.field", "not a buffer"),
        // An index on something that is not an array.
        ("iCount[1]", "not an array"),
    ];
    for (expression, reason) in cases {
        for context in ["hover", "watch", "repl", "clipboard"] {
            let response = dap.request(
                "evaluate",
                json!({"expression": expression, "context": context}),
            );
            assert_eq!(response["success"], false, "{expression:?} in {context}");
            let message = text(&response, "message");
            assert!(message.contains(reason), "{expression:?}: {message}");
        }
    }
    // Many names that the lists do not show use no watch: the watches that the AVM cannot
    // remove are still all free.
    for index in 0..100 {
        let response = dap.request("evaluate", json!({"expression": format!("Kw{index}-name")}));
        assert_eq!(response["success"], false, "{response}");
    }
    let item = dap.ok("evaluate", json!({"expression": "aBig[7]"}));
    assert_eq!(text(&item, "result"), "0");
}

/// Stopped at `getter.p` line 6. A hover or a watch never runs program code. The AVM runs the
/// getter of a property each time it reads it (`watch`, `show watch`, `GET-CLASS-INFO`, and
/// `list variables` in a method), and `Counted` counts the runs in `Runs`. The Variables view
/// reads the object when the person opens it; nothing else may.
pub fn a_hover_runs_no_getter(dap: &mut Dap) {
    let scopes = scopes(dap, 1);
    let locals = variables(dap, reference_of(&scopes, "Locals"));
    // The hover of an object variable. VS Code shows the children of a hover as a tree and asks
    // for them at once, which is `GET-CLASS-INFO`: so the answer has no reference to ask.
    let hover = evaluate(dap, "oCounted");
    assert!(
        text(&hover, "result").starts_with("Counted (id "),
        "{hover}"
    );
    assert_eq!(reference(&hover), 0, "{hover}");
    let children = dap.request(
        "variables",
        json!({"variablesReference": reference(&hover)}),
    );
    assert_ne!(children["success"], true, "{children}");

    // Opening the object lists its properties with their values: the getter runs once. The
    // row of `Runs` comes before the row of `Hits`, so it shows the count from before: the
    // hover and the request that followed it ran nothing.
    let object = reference(named(&locals, "oCounted"));
    let first = variables(dap, object);
    assert_eq!(text(named(&first, "Runs"), "value"), "0");
    assert_eq!(text(named(&first, "Hits"), "value"), "1");

    // The property, a method and a name that the class does not have: none is sent, in any
    // context, and each is a different one so that a watch that was sent could not be the same.
    for expression in ["oCounted:Hits", "oCounted:Peek", "oCounted:Nothing"] {
        for context in ["hover", "watch", "repl", "clipboard"] {
            let response = dap.request(
                "evaluate",
                json!({"expression": expression, "context": context}),
            );
            assert_eq!(response["success"], false, "{expression} in {context}");
            let message = text(&response, "message");
            assert!(message.contains("variable of its class"), "{message}");
        }
    }
    // A variable of the class is answered from what the view showed, as often as the editor
    // asks, and the AVM is not asked.
    for _ in 0..3 {
        let runs = dap.ok(
            "evaluate",
            json!({"expression": "oCounted:Runs", "context": "hover"}),
        );
        assert_eq!(text(&runs, "result"), "0");
        let plain = dap.ok("evaluate", json!({"expression": "oCounted:Plain"}));
        assert_eq!(text(&plain, "result"), "\"plain\"");
    }
    // The count moved by the one run of the first opening, and by nothing else.
    let second = variables(dap, object);
    assert_eq!(text(named(&second, "Runs"), "value"), "1");
    assert_eq!(text(named(&second, "Hits"), "value"), "2");
}

/// Stopped at `getter.p` line 6. A handle gives its attributes, and no method.
pub fn a_handle_gives_no_method(dap: &mut Dap) {
    open_frame(dap);
    for member in ["DELETE-ME", "GET-NEXT", "BUFFER-RELEASE", "NoSuchMember"] {
        let response = dap.request(
            "evaluate",
            json!({"expression": format!("hProc:{member}"), "context": "hover"}),
        );
        assert_eq!(response["success"], false, "{member}");
        assert!(
            text(&response, "message").contains("not an attribute"),
            "{response}"
        );
    }
}

/// Stopped in `Counted:Peek`, line 12. The AVM runs the getter of each property of the object
/// when it lists the frame, so a stop reads the lists of a frame once and keeps them: a second
/// `scopes` for the frame, or a hover over a name, does not list the frame again.
pub fn a_method_frame_is_listed_once_for_each_stop(dap: &mut Dap) {
    let first = scopes(dap, 1);
    assert_eq!(scope_names(&first), ["Locals", "THIS-OBJECT"]);
    let members = variables(dap, reference_of(&first, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Runs"), "value"), "0");
    assert_eq!(text(named(&members, "Hits"), "value"), "1");
    // The same stop: the same lists, and hovers over the names read from them.
    let again = scopes(dap, 1);
    let members = variables(dap, reference_of(&again, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Hits"), "value"), "1");
    assert_eq!(text(&evaluate(dap, "Hits"), "result"), "1");
    assert_eq!(text(&evaluate(dap, "iSeen"), "result"), "0");
    // The next stop lists the frame again, and the getter has run once more.
    assert_eq!(dap.step("next")["reason"], "step");
    let next = scopes(dap, 1);
    let members = variables(dap, reference_of(&next, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Runs"), "value"), "1");
    assert_eq!(text(named(&members, "Hits"), "value"), "2");
}

/// Stopped at `values.p` line 37, with no `scopes` request yet. A hover answers from the lists
/// of this stop and never reads them; another context reads the lists of a frame that is not a
/// method.
pub fn a_hover_before_the_view_is_refused(dap: &mut Dap) {
    let hover = dap.request(
        "evaluate",
        json!({"expression": "iCount", "context": "hover"}),
    );
    assert_eq!(hover["success"], false, "{hover}");
    assert!(
        text(&hover, "message").contains("open the Variables view"),
        "{hover}"
    );
    let watch = dap.ok(
        "evaluate",
        json!({"expression": "iCount", "context": "watch"}),
    );
    assert_eq!(text(&watch, "result"), "1");
    assert_eq!(text(&evaluate(dap, "iCount"), "result"), "1");
}

/// Stopped in `Counted:Peek`, line 12, with no `scopes` request yet. The AVM runs the getter of
/// each property of the object when it lists the frame of a method, so no evaluate lists it: the
/// first read of the lists is the person's, and it finds the count at 0.
pub fn nothing_lists_the_frame_of_a_method_but_the_view(dap: &mut Dap) {
    for context in ["hover", "watch", "repl", "clipboard"] {
        for frame in [None, Some(1)] {
            let mut arguments = json!({"expression": "iSeen", "context": context});
            if let Some(frame) = frame {
                arguments["frameId"] = json!(frame);
            }
            let response = dap.request("evaluate", arguments);
            assert_eq!(response["success"], false, "{context} {frame:?}");
            assert!(
                text(&response, "message").contains("open the Variables view"),
                "{response}"
            );
        }
    }
    let first = scopes(dap, 1);
    let members = variables(dap, reference_of(&first, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Runs"), "value"), "0");
    assert_eq!(text(named(&members, "Hits"), "value"), "1");
    // With the lists read, the hover answers from them.
    assert_eq!(text(&evaluate(dap, "iSeen"), "result"), "0");
}

/// Stopped at `share.p` line 7. The AVM keeps a watch for the session and reads every watch
/// again, in the frame that is selected, at each `show watch`. `dsShared` is a dataset here, and
/// a property that counts its getter's runs in `ShareB:Probe`: a read there that sent a watch
/// would run it. The adapter refuses every read that needs a watch while a watched name is a
/// property in the frame.
pub fn a_watch_is_never_read_in_a_frame_where_its_name_is_a_property(dap: &mut Dap) {
    let main = scopes(dap, 1);
    let datasets = variables(dap, reference_of(&main, "Datasets"));
    let attributes = variables(dap, reference(named(&datasets, "dsShared")));
    assert_eq!(text(named(&attributes, "NUM-BUFFERS"), "value"), "1");

    assert_eq!(dap.step("next")["reason"], "step");
    assert_eq!(dap.step("stepIn")["reason"], "step");
    assert_eq!(dap.frames()[0].0, "ShareB:Probe");
    // The lists of the method run the getter once. `Runs` shows the count from before.
    let top = scopes(dap, 1);
    let members = variables(dap, reference_of(&top, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Runs"), "value"), "0");
    assert_eq!(text(named(&members, "dsShared"), "value"), "1");
    // A handle of the method has attributes that are watches: the AVM would read the old watch
    // of `dsShared:NUM-BUFFERS` in this frame too, where `dsShared` is the property.
    for context in ["hover", "watch", "repl", "clipboard"] {
        let response = dap.request(
            "evaluate",
            json!({"expression": "hLocal:NAME", "context": context}),
        );
        assert_eq!(response["success"], false, "{context}: {response}");
        let message = text(&response, "message");
        assert!(
            message.contains("dsshared") && message.contains("property"),
            "{context}: {message}"
        );
    }
    // A set sends no watch, but it is a read through the AVM in the frame too: it is refused
    // for the same reason.
    let locals = reference_of(&top, "Locals");
    refused(dap, locals, "iB", "3", "dsshared");
    // The next stop lists the frame again: the getter ran once more for that list and for
    // nothing else, so the refused reads sent no command.
    assert_eq!(dap.step("next")["reason"], "step");
    let next = scopes(dap, 1);
    let members = variables(dap, reference_of(&next, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Runs"), "value"), "1");
    assert_eq!(text(named(&members, "dsShared"), "value"), "2");
}

/// Stopped in `Counted:Peek`, line 19. `GET-ARRAY` of an array property runs its indexed getter
/// once for each item (listing the frame does not): `SlotRuns` counts those runs. VS Code opens
/// the root of a hover at once, so a hover over an array property must give no reference.
pub fn a_hover_over_an_array_property_runs_no_getter(dap: &mut Dap) {
    let first = scopes(dap, 1);
    let members = variables(dap, reference_of(&first, "THIS-OBJECT"));
    // The list ran each getter once, and each row shows the count from before.
    assert_eq!(text(named(&members, "SlotRuns"), "value"), "0");
    let property = named(&members, "Slots");
    assert_eq!(text(property, "type"), "INTEGER[3]");

    let hover = evaluate(dap, "Slots");
    assert_eq!(reference(&hover), 0, "{hover}");
    let children = dap.request(
        "variables",
        json!({"variablesReference": reference(&hover), "filter": "indexed"}),
    );
    assert_ne!(children["success"], true, "{children}");

    // The next stop lists the frame again. The list runs no getter of `Slots`, so any run that
    // shows is the hover's.
    assert_eq!(dap.step("next")["reason"], "step");
    let next = scopes(dap, 1);
    let members = variables(dap, reference_of(&next, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "SlotRuns"), "value"), "0");
}

/// Stopped in `Inc:Peek` at a line that an include holds, with no `scopes` request yet. The file
/// of the line is the include, so only the program and the unit say that the frame is a method
/// (`stops::is_procedure`). No evaluate lists it: the AVM runs the getter of each property to list
/// the frame of a method, and the Watch view sends an evaluate at each stop with no click.
pub fn nothing_lists_a_method_that_stopped_in_an_include(dap: &mut Dap) {
    for context in ["watch", "hover", "repl", "clipboard"] {
        for frame in [None, Some(1)] {
            let mut arguments = json!({"expression": "iSeen", "context": context});
            if let Some(frame) = frame {
                arguments["frameId"] = json!(frame);
            }
            let response = dap.request("evaluate", arguments);
            assert_eq!(response["success"], false, "{context} {frame:?}");
            assert!(
                text(&response, "message").contains("open the Variables view"),
                "{response}"
            );
        }
    }
    assert_eq!(dap.frames()[0].0, "Inc:Peek");
    // The first list is the person's, and it finds the count at 0.
    let first = scopes(dap, 1);
    let members = variables(dap, reference_of(&first, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Runs"), "value"), "0");
    assert_eq!(text(named(&members, "Hits"), "value"), "1");
}

/// Sets a value, as the editor does when the person edits it in the Variables view.
pub fn set(dap: &mut Dap, reference: i64, name: &str, value: &str) -> Value {
    dap.request(
        "setVariable",
        json!({"variablesReference": reference, "name": name, "value": value}),
    )
}

fn set_ok(dap: &mut Dap, reference: i64, name: &str, value: &str) -> Value {
    let response = set(dap, reference, name, value);
    assert_eq!(response["success"], true, "{name} = {value}: {response}");
    // The value that the editor shows is the one that the AVM gave back after the set.
    assert_eq!(
        response["body"]["readBack"], true,
        "{name} = {value}: {response}"
    );
    response["body"].clone()
}

fn refused(dap: &mut Dap, reference: i64, name: &str, value: &str, why: &str) {
    let response = set(dap, reference, name, value);
    assert_eq!(response["success"], false, "{name} = {value}: {response}");
    let message = text(&response, "message");
    assert!(message.contains(why), "{name} = {value}: {message}");
}

pub fn locals_of(dap: &mut Dap, frame_id: u64) -> (i64, Vec<Value>) {
    let scopes = scopes(dap, frame_id);
    let reference = reference_of(&scopes, "Locals");
    (reference, variables(dap, reference))
}

/// Stopped at `setvals.p` line 36. The person sets a variable of each type that a constant
/// fits, the value that the editor shows is the one that the AVM holds, and the program goes on
/// with it. A value that the adapter cannot write as a constant is refused with its reason, and
/// a type that `assign` does not take is refused before anything is sent.
pub fn set_scalars(dap: &mut Dap) {
    let (locals_ref, locals) = locals_of(dap, 1);
    assert_eq!(text(named(&locals, "iNum"), "value"), "1");
    let body = set_ok(dap, locals_ref, "iNum", "41");
    assert_eq!(text(&body, "value"), "41");
    assert_eq!(text(&body, "type"), "INTEGER");
    assert_eq!(
        text(&set_ok(dap, locals_ref, "cText", "omega"), "value"),
        "\"omega\""
    );
    let spaced = set_ok(dap, locals_ref, "cText", "\"two words\"");
    assert_eq!(text(&spaced, "value"), "\"two words\"");
    assert_eq!(
        text(&set_ok(dap, locals_ref, "dRate", "3.25"), "value"),
        "3.25"
    );
    assert_eq!(text(&set_ok(dap, locals_ref, "lFlag", "no"), "value"), "no");
    // The lists that this stop kept show the new values: the editor reads the scope again, and
    // a hover answers from them.
    let again = variables(dap, locals_ref);
    assert_eq!(text(named(&again, "iNum"), "value"), "41");
    assert_eq!(text(named(&again, "cText"), "value"), "\"two words\"");
    assert_eq!(text(named(&again, "lFlag"), "value"), "no");
    assert_eq!(text(&evaluate(dap, "iNum"), "result"), "41");
    // The unknown value.
    assert_eq!(text(&set_ok(dap, locals_ref, "dRate", "?"), "value"), "?");
    set_ok(dap, locals_ref, "dRate", "2.5");

    refused(dap, locals_ref, "iNum", "abc", "whole number");
    refused(dap, locals_ref, "iNum", "4 + 1", "whole number");
    refused(dap, locals_ref, "lFlag", "maybe", "yes, no");
    refused(dap, locals_ref, "cText", "\"a~nb\"", "line break");
    refused(dap, locals_ref, "lcBig", "x", "LONGCHAR");
    refused(dap, locals_ref, "oSet", "x", "object");
    refused(dap, locals_ref, "hQuery", "5", "handle");
    // A name that this stop did not show.
    refused(dap, locals_ref, "iNoSuch", "1", "not known");
    // The AVM refuses a number that does not fit in an INTEGER, and its text is the error.
    refused(dap, locals_ref, "iNum", "99999999999", "too large");
    assert_eq!(text(&evaluate(dap, "iNum"), "result"), "41");

    // The program goes on with the value that was set.
    assert_eq!(dap.step("next")["reason"], "step");
    let (_, next) = locals_of(dap, 1);
    assert_eq!(text(named(&next, "iAfter"), "value"), "42");
    assert_eq!(text(named(&next, "cText"), "value"), "\"two words\"");
    assert_eq!(text(named(&next, "lFlag"), "value"), "no");
}

/// Stopped at `setvals.p` line 36. A field of a temp-table and an item of an array are set, and
/// the AVM is asked again when the editor opens them.
pub fn set_fields_and_items(dap: &mut Dap) {
    let (_, locals) = locals_of(dap, 1);
    let array = reference(named(&locals, "aInt"));
    let items = variables_with(dap, array, json!({"filter": "indexed"}));
    assert_eq!(text(named(&items, "[2]"), "value"), "20");
    assert_eq!(text(&set_ok(dap, array, "[2]", "30"), "value"), "30");
    refused(dap, array, "[2]", "x", "whole number");
    let items = variables_with(dap, array, json!({"filter": "indexed"}));
    assert_eq!(text(named(&items, "[1]"), "value"), "10");
    assert_eq!(text(named(&items, "[2]"), "value"), "30");

    let scopes = scopes(dap, 1);
    let tables = variables(dap, reference_of(&scopes, "Temp-tables"));
    let fields = reference(named(&tables, "ttSet"));
    let rows = variables(dap, fields);
    assert_eq!(text(named(&rows, "sNum"), "value"), "1");
    assert_eq!(text(&set_ok(dap, fields, "sNum", "5"), "value"), "5");
    assert_eq!(
        text(&set_ok(dap, fields, "sText", "later"), "value"),
        "\"later\""
    );
    let rows = variables(dap, fields);
    assert_eq!(text(named(&rows, "sNum"), "value"), "5");
    assert_eq!(text(named(&rows, "sText"), "value"), "\"later\"");
    // A scope that lists buffers and temp-tables sets nothing itself.
    refused(
        dap,
        reference_of(&scopes, "Temp-tables"),
        "ttSet",
        "x",
        "not a variable",
    );
}

/// Stopped in `sub` of `setvals.p`, line 19. A parameter and a local are set, and so is a
/// variable of the caller; the next stop in the caller shows what the AVM holds.
pub fn set_parameters_and_caller_frames(dap: &mut Dap) {
    let scopes_top = scopes(dap, 1);
    let parameters = reference_of(&scopes_top, "Parameters");
    let shown = variables(dap, parameters);
    assert_eq!(text(named(&shown, "ioNum"), "type"), "INPUT-OUTPUT INTEGER");
    assert_eq!(text(&set_ok(dap, parameters, "ioNum", "9"), "value"), "9");
    let locals = reference_of(&scopes_top, "Locals");
    assert_eq!(text(&set_ok(dap, locals, "iLoc", "8"), "value"), "8");
    assert_eq!(text(&evaluate(dap, "ioNum"), "result"), "9");
    assert_eq!(text(&evaluate(dap, "iLoc"), "result"), "8");

    // The caller's frame is the second: its variable is set in its own frame.
    let (caller_locals, _) = locals_of(dap, 2);
    assert_eq!(
        text(&set_ok(dap, caller_locals, "iAfter", "77"), "value"),
        "77"
    );
    // `iAfter` is a variable of the program, so the frame of `sub` lists it as well: what this
    // stop kept for that frame says the new value, in the lists that `evaluate` reads and in the
    // scope that the editor opened before the set.
    let in_sub = dap.ok(
        "evaluate",
        json!({"expression": "iAfter", "frameId": 1, "context": "hover"}),
    );
    assert_eq!(text(&in_sub, "result"), "77", "{in_sub}");
    let sub_locals = variables(dap, locals);
    assert_eq!(text(named(&sub_locals, "iAfter"), "value"), "77");
    assert_eq!(dap.step("stepOut")["reason"], "step");
    let (_, back) = locals_of(dap, 1);
    assert_eq!(text(named(&back, "iAfter"), "value"), "77");
}

/// Stopped at `setvals.p` line 36. `assign` of a property runs its setter, and the adapter never
/// runs program code for the person: a property of an object, and every member that the view
/// showed through an object, are refused, and `Sets`, which the setter counts in, stays at 0.
pub fn a_property_of_an_object_is_never_set(dap: &mut Dap) {
    let (_, locals) = locals_of(dap, 1);
    let object = reference(named(&locals, "oSet"));
    let members = variables(dap, object);
    assert_eq!(text(named(&members, "Sets"), "value"), "0");
    refused(dap, object, "Prop", "5", "not a variable");
    refused(dap, object, "Plain", "\"x\"", "not a variable");
    refused(dap, object, "Sets", "5", "not a variable");
    // Into the method, whose frame lists the object again from the AVM.
    assert_eq!(dap.step("next")["reason"], "step");
    assert_eq!(dap.step("next")["reason"], "step");
    assert_eq!(dap.step("stepIn")["reason"], "step");
    assert_eq!(dap.frames()[0].0, "Setter:Look");
    let top = scopes(dap, 1);
    let members = variables(dap, reference_of(&top, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Sets"), "value"), "0");
    assert_eq!(text(named(&members, "Plain"), "value"), "\"plain\"");
}

/// Stopped in `Setter:Look`, line 12. In the frame of a method the lists show the members of
/// `THIS-OBJECT`: a variable of the object is set, a property is refused, and the setter has not
/// run when the program stops again.
pub fn a_property_of_this_object_is_never_set(dap: &mut Dap) {
    let top = scopes(dap, 1);
    let this = reference_of(&top, "THIS-OBJECT");
    let members = variables(dap, this);
    assert_eq!(text(named(&members, "Sets"), "value"), "0");
    refused(dap, this, "Prop", "5", "property");
    assert_eq!(
        text(&set_ok(dap, this, "Plain", "\"changed\""), "value"),
        "\"changed\""
    );
    assert_eq!(dap.step("next")["reason"], "step");
    let next = scopes(dap, 1);
    let members = variables(dap, reference_of(&next, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Plain"), "value"), "\"changed\"");
    assert_eq!(text(named(&members, "Sets"), "value"), "0");
}

/// Stopped at `setvals.p` line 36. A handle that holds an id opens as the attributes of what it
/// names, read with `display`; a handle that holds nothing does not open; nothing sets a handle
/// or one of its attributes, and a hover gives no tree for it.
pub fn handles_open_as_their_attributes(dap: &mut Dap) {
    let (locals_ref, locals) = locals_of(dap, 1);
    let query = named(&locals, "hQuery");
    assert!(reference(query) > 0, "{query}");
    assert_eq!(reference(named(&locals, "hNone")), 0);
    assert_eq!(text(named(&locals, "hNone"), "value"), "?");
    let attributes = variables(dap, reference(query));
    assert_eq!(text(named(&attributes, "TYPE"), "value"), "\"QUERY\"");
    assert_eq!(text(named(&attributes, "IS-OPEN"), "value"), "yes");
    assert_eq!(
        text(named(&attributes, "PREPARE-STRING"), "value"),
        "\"FOR EACH ttSet\""
    );
    assert_eq!(text(named(&attributes, "NUM-BUFFERS"), "value"), "1");
    assert!(read_only(named(&attributes, "TYPE")));
    let buffer = variables(dap, reference(named(&locals, "hBuf")));
    assert_eq!(text(named(&buffer, "TYPE"), "value"), "\"BUFFER\"");
    assert_eq!(text(named(&buffer, "NAME"), "value"), "\"ttSet\"");
    assert_eq!(text(named(&buffer, "TABLE"), "value"), "\"ttSet\"");
    assert_eq!(text(named(&buffer, "NUM-FIELDS"), "value"), "2");
    // No method is an attribute, and no attribute is set.
    for method in ["GET-FIRST", "QUERY-CLOSE", "GET-NEXT"] {
        assert!(
            attributes.iter().all(|row| row["name"] != method),
            "{method}"
        );
    }
    refused(dap, reference(query), "IS-OPEN", "no", "not a variable");
    refused(dap, locals_ref, "hQuery", "1", "handle");
    let hover = evaluate(dap, "hQuery");
    assert_eq!(reference(&hover), 0, "{hover}");
}

/// Stopped in `SetBase:Show`, line 6, of an object of `SetDerived`. The derived class has a
/// property `Tag`, and the base class a private variable `Tag`. The AVM reads `THIS-OBJECT:Tag`
/// in the class of the object, so the property: a set through that name runs its setter
/// (observed on 12.8.9). A plain `Tag` is read in the class of the method. The adapter sets the
/// member by its plain name, and `Sets`, which the setter of the derived class counts in, stays
/// at 0.
pub fn a_member_that_a_property_of_the_object_hides_is_set_by_its_plain_name(dap: &mut Dap) {
    let top = scopes(dap, 1);
    let this = reference_of(&top, "THIS-OBJECT");
    let members = variables(dap, this);
    assert_eq!(text(named(&members, "Tag"), "value"), "5");
    let body = set_ok(dap, this, "Tag", "7");
    assert_eq!(text(&body, "value"), "7");
    // The object in the frame of the caller lists the members of its derived class.
    let (_, locals) = locals_of(dap, 2);
    let derived = variables(dap, reference(named(&locals, "oDer")));
    assert_eq!(text(named(&derived, "Sets"), "value"), "0");
    assert_eq!(text(&evaluate(dap, "Tag"), "result"), "7");
}

/// Stopped in `Setter:Shadow`, line 20. The local `Prop` has the name of the property `Prop` of
/// the object: it is not set (the AVM reads a name in the class of the object, and a property
/// would run its setter), and the member `Plain` has no other row of its name, so it is set.
pub fn a_local_that_has_the_name_of_a_property_is_not_set(dap: &mut Dap) {
    let top = scopes(dap, 1);
    let locals = reference_of(&top, "Locals");
    let this = reference_of(&top, "THIS-OBJECT");
    assert_eq!(text(named(&variables(dap, locals), "Prop"), "value"), "3");
    refused(dap, locals, "Prop", "9", "property");
    refused(dap, this, "Prop", "9", "property");
    assert_eq!(
        text(&set_ok(dap, this, "Plain", "\"later\""), "value"),
        "\"later\""
    );
    let members = variables(dap, this);
    assert_eq!(text(named(&members, "Plain"), "value"), "\"later\"");
    assert_eq!(text(named(&members, "Sets"), "value"), "0");
}

/// Stopped in `ReadBase:Show`, line 10, of an object of `ReadDerived`. The derived class has the
/// properties `aTag` (an array) and `oTag` (an object), and the base class private variables of
/// those names. The AVM reads `THIS-OBJECT:aTag` in the class of the object: `GET-ARRAY` and
/// `GET-CLASS-INFO` of that name ran the getters of the derived class and gave their values
/// (observed on 12.8.9, 99 and "derived"), which the list of the frame does not show. Every read
/// of a member uses its plain name, which is read in the class of the frame: the values are the
/// ones of the base class and `Gets`, which the getters of the derived class count in, stays 0.
pub fn a_member_is_read_by_its_plain_name_in_the_class_of_the_frame(dap: &mut Dap) {
    let top = scopes(dap, 1);
    let this = reference_of(&top, "THIS-OBJECT");
    let members = variables(dap, this);
    assert_eq!(text(named(&members, "Gets"), "value"), "0");
    // The array opens with the values of the variable of the base class.
    let array = named(&members, "aTag");
    assert_eq!(text(array, "type"), "INTEGER[3]");
    assert_eq!(text(array, "evaluateName"), "aTag");
    let items = variables_with(dap, reference(array), json!({"filter": "indexed"}));
    assert_eq!(text(named(&items, "[1]"), "value"), "11");
    assert_eq!(text(named(&items, "[2]"), "value"), "12");
    // The object opens as the object of the base class.
    let object = named(&members, "oTag");
    assert_eq!(text(object, "evaluateName"), "oTag");
    let fields = variables(dap, reference(object));
    assert_eq!(text(named(&fields, "Caption"), "value"), "\"base\"");
    // The name that a person writes in a watch or a hover reads the same.
    assert_eq!(text(&evaluate(dap, "THIS-OBJECT:aTag[2]"), "result"), "12");
    assert_eq!(text(&evaluate(dap, "aTag[2]"), "result"), "12");
    let hovered = evaluate(dap, "THIS-OBJECT:oTag");
    assert!(
        text(&hovered, "result").starts_with("ReadInner (id "),
        "{hovered}"
    );
    // The next stop lists the frame again. No getter of the derived class ran for any read.
    assert_eq!(dap.step("next")["reason"], "step");
    let next = scopes(dap, 1);
    let members = variables(dap, reference_of(&next, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Gets"), "value"), "0");
}

/// Stopped in `ReadShadow:Shadow`, line 13. The local array `aProp` has the name of an array
/// property of the object, which the list shows as well. The plain name reads the local, so the
/// local opens with its own values, and the member has no form that the AVM reads in the class of
/// the frame: it opens as the reason, and nothing is asked.
pub fn a_member_that_a_local_shares_its_name_with_is_not_read(dap: &mut Dap) {
    let top = scopes(dap, 1);
    let locals = variables(dap, reference_of(&top, "Locals"));
    let items = variables_with(
        dap,
        reference(named(&locals, "aProp")),
        json!({"filter": "indexed"}),
    );
    assert_eq!(text(named(&items, "[1]"), "value"), "21");
    let members = variables(dap, reference_of(&top, "THIS-OBJECT"));
    let member = named(&members, "aProp");
    assert!(reference(member) > 0, "{member}");
    let children = variables(dap, reference(member));
    assert_eq!(children.len(), 1, "{children:?}");
    let reason = text(&children[0], "value");
    assert!(reason.contains("shares its name"), "{reason}");
    // A hover or a watch of the member by the long name is refused with the reason too.
    for expression in ["THIS-OBJECT:aProp[2]", "THIS-OBJECT:aProp"] {
        let response = dap.request(
            "evaluate",
            json!({"expression": expression, "context": "hover"}),
        );
        assert_eq!(response["success"], false, "{expression}: {response}");
        assert!(text(&response, "message").contains("shares its name"));
    }
}

/// Stopped in `inner` of `shadow.p`, line 4. The local `iX` and the variable `iX` of the program
/// are two rows of one frame with one name. The AVM answers the name for the local (observed on
/// 12.8.9: `assign VARIABLE iX = 9` changed the local and `display iX` read it), and the editor
/// names a row by its name only, so no set of either row is made, and nothing is sent.
pub fn a_name_that_two_rows_of_a_frame_share_is_not_set(dap: &mut Dap) {
    let (locals, rows) = locals_of(dap, 1);
    let values: Vec<String> = rows
        .iter()
        .filter(|row| row["name"] == "iX")
        .map(|row| text(row, "value"))
        .collect();
    assert_eq!(values, ["2", "1"], "{rows:?}");
    refused(dap, locals, "iX", "9", "shares its name");
    let (_, after) = locals_of(dap, 1);
    let values: Vec<String> = after
        .iter()
        .filter(|row| row["name"] == "iX")
        .map(|row| text(row, "value"))
        .collect();
    assert_eq!(values, ["2", "1"], "{after:?}");
}

/// Stopped in `inner` of `shareparam.p`, line 7. The parameters `iP` and `aP` have the names of
/// a variable and an array of the program, which the frame lists as well. The AVM reads the
/// parameter for a name and sets the variable for `assign VARIABLE` (observed on 12.8.9: `display
/// p` gave the parameter after `assign VARIABLE p = 5`, and `GET-ARRAY p` gave the parameter's
/// array), so no row of such a name is set, and the array that the variable's row opens to is
/// not read. A set in the caller's frame, where the name is one row, is true to the AVM there,
/// and the lists of the frame of `inner` are read again and show the program's variable.
pub fn a_parameter_that_has_the_name_of_a_variable_is_not_set(dap: &mut Dap) {
    // The stack is known before a set looks at the other frames.
    assert_eq!(dap.frames()[0].0, "inner");
    let top = scopes(dap, 1);
    let locals = reference_of(&top, "Locals");
    let parameters = reference_of(&top, "Parameters");
    let local_rows = variables(dap, locals);
    let parameter_rows = variables(dap, parameters);
    assert_eq!(text(named(&local_rows, "iP"), "value"), "1");
    assert_eq!(text(named(&parameter_rows, "iP"), "value"), "7");
    refused(dap, locals, "iP", "9", "shares its name");
    refused(dap, parameters, "iP", "9", "shares its name");
    // The parameter's array is the one that a read gives, and it opens; the variable's row does
    // not open to it.
    let items = variables_with(
        dap,
        reference(named(&parameter_rows, "aP")),
        json!({"filter": "indexed"}),
    );
    assert_eq!(text(named(&items, "[1]"), "value"), "7");
    let variable = named(&local_rows, "aP");
    assert!(reference(variable) > 0, "{variable}");
    let children = variables(dap, reference(variable));
    assert_eq!(children.len(), 1, "{children:?}");
    assert!(text(&children[0], "value").contains("shares its name"));

    // The caller sets its own `iP`: the one row of that name in its frame.
    let (caller_locals, _) = locals_of(dap, 2);
    assert_eq!(text(&set_ok(dap, caller_locals, "iP", "5"), "value"), "5");
    // The frame of `inner` lists the variable again, and the value is the variable's, not the
    // parameter's that `display iP` would have given.
    let (_, local_rows) = locals_of(dap, 1);
    assert_eq!(text(named(&local_rows, "iP"), "value"), "5");
    let again = scopes(dap, 1);
    let parameter_rows = variables(dap, reference_of(&again, "Parameters"));
    assert_eq!(text(named(&parameter_rows, "iP"), "value"), "7");
}
