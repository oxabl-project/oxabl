//! The import of a reflection dump (`oxabl-codegen builtin-catalog`), through the binary,
//! with synthetic dumps (`tests/fixtures/reflect/`). No OpenEdge is needed.

use serde_json::Value;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

const BIN: &str = env!("CARGO_BIN_EXE_oxabl-codegen");

fn fixture(name: &str) -> String {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/reflect")
        .join(name);
    fs::read_to_string(&path).unwrap_or_else(|e| panic!("reading {}: {e}", path.display()))
}

struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
    out: PathBuf,
}

impl Run {
    fn ok(&self) -> bool {
        self.code == Some(0)
    }

    fn text(&self) -> String {
        fs::read_to_string(&self.out).expect("the import wrote no file")
    }

    fn json(&self) -> Value {
        serde_json::from_str(&self.text()).expect("the catalog is JSON")
    }

    /// The import failed with an exit code of 1, named `line` and wrote no file.
    fn assert_refused(&self, line: usize, fragment: &str) {
        assert_eq!(self.code, Some(1), "exit code; stderr: {}", self.stderr);
        let want = format!("line {line}: ");
        assert!(
            self.stderr.contains(&want),
            "no `{want}` in: {}",
            self.stderr
        );
        assert!(
            self.stderr.contains(fragment),
            "no `{fragment}` in: {}",
            self.stderr
        );
        assert!(
            !self.out.exists(),
            "a refused dump wrote {}",
            self.out.display()
        );
    }
}

/// A crawl that lists every member that `dump` reflects as public or protected, so the filter
/// keeps all of them. A closure type has no page.
fn full_crawl(dump: &str) -> Value {
    let mut types = serde_json::Map::new();
    let mut current: Option<String> = None;
    for line in dump.lines() {
        let fields: Vec<&str> = line.split('\t').collect();
        match fields[0] {
            "REQUEST" if matches!(fields[2], "plain" | "bare") => {
                let name = fields[1].to_string();
                types.insert(
                    name.clone(),
                    serde_json::json!({
                        "kind": "class", "package": "P", "page": "P.html",
                        "methods": [], "properties": [], "events": [],
                    }),
                );
                current = Some(name);
            }
            "REQUEST" => current = None,
            "METHOD" | "PROPERTY" | "EVENT" | "VARIABLE" => {
                let Some(name) = &current else { continue };
                let list = match fields[0] {
                    "METHOD" => "methods",
                    "EVENT" => "events",
                    _ => "properties",
                };
                types[name][list]
                    .as_array_mut()
                    .expect("a list")
                    .push(serde_json::json!({"name": fields[1]}));
            }
            _ => {}
        }
    }
    serde_json::json!({
        "bundle_ids": [], "version": "12.8", "generated_at": "2026-01-01T00:00:00Z",
        "packages": [], "types": types,
    })
}

/// Run the import on `dump`, filtered by a crawl that lists all of its members.
fn import(test: &str, dump: &str) -> Run {
    import_with(test, dump, &full_crawl(dump))
}

/// Run the import on `dump`, filtered by `crawl`. Each test has a directory of its own.
fn import_with(test: &str, dump: &str, crawl: &Value) -> Run {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("builtin_catalog")
        .join(test);
    if dir.exists() {
        fs::remove_dir_all(&dir).expect("clean the test directory");
    }
    fs::create_dir_all(&dir).expect("make the test directory");
    let input = dir.join("dump.txt");
    let out = dir.join("catalog.json");
    let crawl_path = dir.join("crawl.json");
    fs::write(&input, dump).expect("write the dump");
    fs::write(&crawl_path, crawl.to_string()).expect("write the crawl");
    let result = Command::new(BIN)
        .args(["builtin-catalog"])
        .arg(&input)
        .arg("--out")
        .arg(&out)
        .arg("--crawl")
        .arg(&crawl_path)
        .output()
        .expect("run oxabl-codegen");
    Run {
        code: result.status.code(),
        stdout: String::from_utf8_lossy(&result.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&result.stderr).into_owned(),
        out,
    }
}

fn line_number(dump: &str, line: &str) -> usize {
    let index = dump.lines().position(|l| l == line);
    index.unwrap_or_else(|| panic!("the fixture has no line `{line}`")) + 1
}

fn replace_line(dump: &str, from: &str, to: &str) -> String {
    line_number(dump, from);
    dump.lines()
        .map(|l| if l == from { to } else { l })
        .collect::<Vec<_>>()
        .join("\n")
        + "\n"
}

/// The dump without the group that starts at the line `request`: the lines up to the next REQUEST.
fn remove_group(dump: &str, request: &str) -> String {
    let lines: Vec<&str> = dump.lines().collect();
    let start = lines
        .iter()
        .position(|l| *l == request)
        .unwrap_or_else(|| panic!("no `{request}`"));
    let length = lines[start + 1..]
        .iter()
        .position(|l| l.starts_with("REQUEST\t"))
        .unwrap_or(lines.len() - start - 1)
        + 1;
    // Keep the END line when the group is the last one.
    let length = if lines[start + length - 1].starts_with("END\t") {
        length - 1
    } else {
        length
    };
    let kept: Vec<&str> = lines[..start]
        .iter()
        .chain(&lines[start + length..])
        .copied()
        .collect();
    recount(&(kept.join("\n") + "\n"))
}

/// The dump without the `n`-th (from 1) line that equals `line`.
fn remove_nth(dump: &str, line: &str, n: usize) -> String {
    let mut seen = 0;
    let kept: Vec<&str> = dump
        .lines()
        .filter(|l| {
            seen += usize::from(*l == line);
            !(*l == line && seen == n)
        })
        .collect();
    assert!(seen >= n, "`{line}` is not {n} times in the fixture");
    kept.join("\n") + "\n"
}

/// The dump with the `END` count set to its `TYPE` lines.
fn recount(dump: &str) -> String {
    let types = dump.lines().filter(|l| l.starts_with("TYPE\t")).count();
    dump.lines()
        .map(|l| {
            if l.starts_with("END\t") {
                format!("END\t{types}")
            } else {
                l.to_string()
            }
        })
        .collect::<Vec<_>>()
        .join("\n")
        + "\n"
}

fn type_of<'a>(catalog: &'a Value, name: &str) -> &'a Value {
    let types = catalog["types"].as_array().expect("types");
    types
        .iter()
        .find(|t| t["name"] == name)
        .unwrap_or_else(|| panic!("no type {name}"))
}

fn list<'a>(t: &'a Value, key: &str, name: &str) -> Vec<&'a Value> {
    t[key]
        .as_array()
        .expect(key)
        .iter()
        .filter(|m| m["name"] == name)
        .collect()
}

fn strings(values: &Value) -> Vec<String> {
    values
        .as_array()
        .expect("an array")
        .iter()
        .map(|v| v.as_str().expect("a string").to_string())
        .collect()
}

/// A deterministic shuffle of the lines of each type, keeping `ENUM` lines in their order.
fn shuffled(dump: &str, seed: u64, reverse_groups: bool) -> String {
    let mut state = seed | 1;
    let mut next = move || {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        state
    };
    let mut head = Vec::new();
    let mut groups: Vec<Vec<&str>> = Vec::new();
    let mut end = "";
    for line in dump.lines() {
        if line.starts_with("END\t") {
            end = line;
        } else if line.starts_with("REQUEST\t") {
            groups.push(vec![line]);
        } else if let Some(group) = groups.last_mut() {
            group.push(line);
        } else {
            head.push(line);
        }
    }
    let mut out: Vec<String> = head.iter().map(|l| l.to_string()).collect();
    if reverse_groups {
        groups.reverse();
    }
    for group in groups {
        let (first, rest) = group.split_at(2);
        let (fixed, mut loose): (Vec<&str>, Vec<&str>) =
            rest.iter().partition(|l| l.starts_with("ENUM\t"));
        for i in (1..loose.len()).rev() {
            let j = usize::try_from(next() % (i as u64 + 1)).expect("small");
            loose.swap(i, j);
        }
        out.extend(
            first
                .iter()
                .chain(&fixed)
                .chain(&loose)
                .map(|l| l.to_string()),
        );
    }
    out.push(end.to_string());
    out.join("\n") + "\n"
}

#[test]
fn the_catalog_has_its_versions_and_sorted_types() {
    let run = import("versions", &fixture("types.dump"));
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    assert_eq!(catalog["format"], 1);
    assert_eq!(catalog["openedge"], "12.8.9");
    assert_eq!(catalog["proversion"], "12.8");
    let names: Vec<String> = catalog["types"]
        .as_array()
        .unwrap()
        .iter()
        .map(|t| t["name"].as_str().unwrap().to_ascii_lowercase())
        .collect();
    let mut sorted = names.clone();
    sorted.sort();
    assert_eq!(names, sorted, "types are sorted by folded name");
    assert!(names.len() > 10, "{names:?}");
    // One member on one line: a change of one signature is a change of one line.
    let put_bytes = run
        .text()
        .lines()
        .filter(|l| l.contains("\"name\":\"PutBytes\""))
        .count();
    assert_eq!(put_bytes, 5);
}

#[test]
fn lines_in_another_order_give_the_same_bytes() {
    for name in ["types.dump", "generic.dump"] {
        let dump = fixture(name);
        let base = import(&format!("order-{name}"), &dump);
        assert!(base.ok(), "{}", base.stderr);
        for (seed, reverse) in [(7_u64, false), (90_210, false), (31_337, true)] {
            let other = shuffled(&dump, seed, reverse);
            assert_ne!(other, dump, "the shuffle changed nothing for {name}");
            let run = import(&format!("order-{name}-{seed}"), &other);
            assert!(run.ok(), "{}", run.stderr);
            assert_eq!(
                run.text(),
                base.text(),
                "{name}, seed {seed}, groups reversed: {reverse}"
            );
        }
    }
}

#[test]
fn members_are_sorted_by_name_then_by_parameter_types() {
    let run = import("member-order", &fixture("types.dump"));
    let catalog = run.json();
    let bucket = type_of(&catalog, "OpenEdge.Core.ByteBucket");
    let types: Vec<String> = bucket["methods"]
        .as_array()
        .unwrap()
        .iter()
        .map(|m| {
            let params = m["params"].as_array().unwrap();
            params
                .iter()
                .map(|p| p["type"].as_str().unwrap())
                .collect::<Vec<_>>()
                .join(";")
        })
        .collect();
    assert_eq!(
        types,
        [
            "INT64;INT64",
            "MEMPTR",
            "OpenEdge.Core.ByteBucket",
            "OpenEdge.Core.Memptr"
        ]
    );
}

#[test]
fn a_type_parameter_is_a_position_that_both_runs_show_with_their_sentinel() {
    let run = import("generic", &fixture("generic.dump"));
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    let list_type = type_of(&catalog, "Progress.Collections.List");
    assert_eq!(strings(&list_type["type_params"]), ["T"]);
    assert_eq!(
        strings(&list_type["implements"]),
        ["Progress.Collections.IList<T>"]
    );
    let adds = list(list_type, "methods", "Add");
    let element = |m: &Value| m["params"].as_array().unwrap().last().unwrap()["type"].clone();
    assert_eq!(adds.len(), 2);
    assert!(adds.iter().all(|m| element(m) == "T"), "{adds:?}");
    // A nested generic instance gets the parameter inside its arguments.
    let iterator = list(list_type, "methods", "GetIterator")[0];
    assert_eq!(iterator["returns"], "Progress.Collections.IIterator<T>");
    assert_eq!(
        list(list_type, "methods", "ToArray")[0]["returns"],
        "T EXTENT"
    );
    // Two overloads that the bare run reads alike pair up by their runs.
    let finds: Vec<String> = list(list_type, "methods", "Find")
        .iter()
        .map(|m| m["params"][0]["type"].as_str().unwrap().to_string())
        .collect();
    assert_eq!(finds, ["Progress.Lang.Object", "T"]);
    let map = type_of(&catalog, "Progress.Collections.HashMap");
    assert_eq!(strings(&map["type_params"]), ["K", "V"]);
    let swap = list(map, "methods", "Swap")[0];
    assert_eq!(swap["params"][0]["type"], "V");
    assert_eq!(swap["params"][1]["type"], "K");
    assert_eq!(list(map, "methods", "Get")[0]["returns"], "V");
}

#[test]
fn a_position_that_shows_the_sentinel_in_one_run_only_stays_a_class() {
    let run = import("generic-class", &fixture("generic.dump"));
    let catalog = run.json();
    let list_type = type_of(&catalog, "Progress.Collections.List");
    // Both runs give `AppError` (the sentinel of run A) for `Failure`: it is a class.
    assert_eq!(
        list(list_type, "methods", "Failure")[0]["returns"],
        "Progress.Lang.AppError"
    );
    assert_eq!(
        list(list_type, "methods", "Wrap")[0]["returns"],
        "Progress.Lang.Object"
    );
    // The arguments that both runs give stay.
    let map = type_of(&catalog, "Progress.Collections.HashMap");
    assert_eq!(
        list(map, "properties", "Keys")[0]["type"],
        "Progress.Collections.ISet<OpenEdge.Core.String>"
    );
}

#[test]
fn two_runs_that_disagree_at_a_position_are_an_error() {
    let dump = fixture("generic.dump");
    let a = "METHOD\tAdd\tPublic\t-\tLogical:-:0\tInput:element:Object:Progress.Lang.AppError:0";
    let b = "METHOD\tAdd\tPublic\t-\tLogical:-:0\tInput:element:Object:Progress.Json.ObjectModel.JsonObject:0";
    let want = line_number(&dump, a);
    let other = "METHOD\tAdd\tPublic\t-\tLogical:-:0\tInput:element:Object:OpenEdge.Core.String:0";
    let run = import("generic-disagree", &replace_line(&dump, b, other));
    run.assert_refused(want, "at one position");
    // The sentinel of run B at the place of run A's sentinel of another index disagrees too.
    let swapped = "METHOD\tAdd\tPublic\t-\tLogical:-:0\tInput:element:Object:Progress.Json.ObjectModel.JsonArray:0";
    let run = import("generic-swapped", &replace_line(&dump, b, swapped));
    run.assert_refused(want, "at one position");
}

#[test]
fn a_generic_type_needs_both_closed_runs() {
    let dump = fixture("generic.dump");
    let request = line_number(&dump, "REQUEST\tProgress.Collections.List<T>\tbare");
    let without = remove_group(&dump, "REQUEST\tProgress.Collections.List<T>\tclosed-b");
    import("generic-missing-run", &without).assert_refused(request, "no closed run");
}

#[test]
fn a_closed_run_names_the_sentinels_of_its_form() {
    let dump = fixture("generic.dump");
    let good = "TYPE\tProgress.Collections.IIterator<Progress.Lang.AppError>\tclass\tgeneric\tProgress.Lang.Object";
    let bad = "TYPE\tProgress.Collections.IIterator<Progress.Lang.SysError>\tclass\tgeneric\tProgress.Lang.Object";
    let want = line_number(&dump, "REQUEST\tProgress.Collections.IIterator<T>\tbare") + 1;
    let run = import("generic-sentinel", &replace_line(&dump, good, bad));
    run.assert_refused(want, "wrong closed name");
}

#[test]
fn the_runs_of_a_generic_type_have_the_members_of_its_bare_run() {
    let dump = fixture("generic.dump");
    let member = "METHOD\tHasNext\tPublic\tabstract\tLogical:-:0\t-";
    let bare = line_number(&dump, member);
    // The closed runs lack a member that the bare run has.
    let without = remove_nth(&remove_nth(&dump, member, 3), member, 2);
    import("generic-member-lost", &without).assert_refused(bare, "closed runs do not have");
    // The bare run lacks a member that the closed runs have.
    let extra = replace_line(
        &dump,
        member,
        &format!("{member}\nMETHOD\tHasPrevious\tPublic\tabstract\tLogical:-:0\t-"),
    );
    let extra = remove_nth(
        &remove_nth(
            &extra,
            "METHOD\tHasPrevious\tPublic\tabstract\tLogical:-:0\t-",
            3,
        ),
        "METHOD\tHasPrevious\tPublic\tabstract\tLogical:-:0\t-",
        2,
    );
    let want = line_number(
        &extra,
        "METHOD\tHasPrevious\tPublic\tabstract\tLogical:-:0\t-",
    );
    let run = import("generic-member-extra", &extra);
    run.assert_refused(want, "closed runs");
    // One run with a member that the other does not have.
    let uneven = remove_nth(&dump, member, 3);
    let run = import("generic-member-uneven", &uneven);
    assert_eq!(run.code, Some(1), "{}", run.stderr);
    assert!(
        run.stderr.contains("another number of such members"),
        "{}",
        run.stderr
    );
    // The interfaces of the closed runs are the interfaces of the bare run.
    let interface = "IMPLEMENTS\tProgress.Collections.IList";
    let lost = remove_nth(
        &remove_nth(
            &dump,
            "IMPLEMENTS\tProgress.Collections.IList<Progress.Lang.AppError>",
            1,
        ),
        "IMPLEMENTS\tProgress.Collections.IList<Progress.Json.ObjectModel.JsonObject>",
        1,
    );
    let type_line = line_number(
        &lost,
        "TYPE\tProgress.Collections.List\tclass\tfinal,generic,serializable\tProgress.Lang.Object",
    );
    assert!(lost.contains(interface));
    import("generic-interface-lost", &lost).assert_refused(type_line, "number of interfaces");
}

#[test]
fn a_closed_run_with_no_bare_run_is_an_error() {
    let dump = fixture("generic.dump");
    let without = remove_group(&dump, "REQUEST\tProgress.Collections.ISet<E>\tbare");
    let closed = line_number(&without, "REQUEST\tProgress.Collections.ISet<E>\tclosed-a");
    import("generic-no-bare", &without).assert_refused(closed, "no bare run");
}

#[test]
fn a_plain_request_has_no_type_parameters() {
    let dump = fixture("generic.dump");
    let bare = "REQUEST\tProgress.Collections.ISet<E>\tbare";
    let run = import(
        "generic-plain",
        &replace_line(
            &dump,
            bare,
            "REQUEST\tProgress.Collections.ISet<E>\tclosure",
        ),
    );
    run.assert_refused(line_number(&dump, bare), "type parameters");
}

#[test]
fn two_names_with_one_value_stay_in_the_order_of_the_dump() {
    let run = import("enums", &fixture("types.dump"));
    let catalog = run.json();
    let scope = type_of(&catalog, "Ccs.BusinessLogic.CommitScopeEnum");
    let pairs: Vec<(String, i64)> = scope["enum"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| {
            (
                e["name"].as_str().unwrap().to_string(),
                e["value"].as_i64().unwrap(),
            )
        })
        .collect();
    let names: Vec<&str> = pairs.iter().map(|(n, _)| n.as_str()).collect();
    assert_eq!(names, ["All", "Row", "Default", "Table", "Nested"]);
    let values: Vec<i64> = pairs.iter().map(|(_, v)| *v).collect();
    assert_eq!(values, [1, 2, 2, 3, 4]);
    // A hyphen in a name, and an order that is not the order of the values.
    let hash = type_of(&catalog, "OpenEdge.Core.HashAlgorithmEnum");
    let names: Vec<String> = hash["enum"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| e["name"].as_str().unwrap().to_string())
        .collect();
    assert_eq!(names, ["SHA-512", "MD5", "SHA-256", "SHA-1"]);
    let flags = type_of(&catalog, "Progress.Reflect.Flags");
    assert_eq!(flags["flags_enum"], true);
    assert_eq!(
        flags["enum"][2],
        serde_json::json!({"name": "Package-Protected", "value": 64})
    );
}

#[test]
fn a_class_name_is_written_as_its_type_spells_it() {
    let run = import("spelling", &fixture("types.dump"));
    let text = run.text();
    assert!(!text.contains("Progress.Lang.error"), "{text}");
    let catalog = run.json();
    let app = type_of(&catalog, "Progress.Lang.AppError");
    assert_eq!(strings(&app["implements"]), ["Progress.Lang.Error"]);
    let wrap = list(app, "methods", "Wrap")[0];
    assert_eq!(wrap["returns"], "Progress.Lang.Error");
    assert_eq!(wrap["params"][0]["type"], "Progress.Lang.Error");
}

#[test]
fn a_class_name_with_no_catalog_type_is_an_error() {
    let dump = fixture("types.dump");
    let wrap = "METHOD\tWrap\tPublic\tstatic\tObject:Progress.Lang.error:0\tInput:source:Object:Progress.Lang.error:0";
    let missing = "METHOD\tWrap\tPublic\tstatic\tObject:Progress.Lang.Missing:0\tInput:source:Object:Progress.Lang.error:0";
    let run = import("unknown-class", &replace_line(&dump, wrap, missing));
    run.assert_refused(
        line_number(&dump, wrap),
        "`Progress.Lang.Missing` names no catalog type",
    );
    let implements = "IMPLEMENTS\tProgress.Lang.error";
    let run = import(
        "unknown-interface",
        &replace_line(&dump, implements, "IMPLEMENTS\tNo.Such.Interface"),
    );
    run.assert_refused(line_number(&dump, implements), "no catalog type");
    // An argument of a generic instance is a class name too.
    let generic = fixture("generic.dump");
    let without = remove_group(&generic, "REQUEST\tOpenEdge.Core.String\tplain");
    let keys = "PROPERTY\tKeys\tPublic\t-\tObject:Progress.Collections.ISet<OpenEdge.Core.String>:0\tPublic\t-";
    let run = import("unknown-argument", &without);
    run.assert_refused(
        line_number(&without, keys),
        "`OpenEdge.Core.String` names no catalog type",
    );
}

#[test]
fn load_failures_are_written_and_no_hidden_name_is() {
    let run = import("hidden", &fixture("types.dump"));
    let catalog = run.json();
    for t in catalog["types"].as_array().unwrap() {
        assert!(t.get("hidden").is_none(), "{t}");
    }
    let text = run.text();
    for name in ["InternalReset", "Prev-Sibling", "mCache", "\"hidden\""] {
        assert!(!text.contains(name), "the catalog holds {name}");
    }
    // The message number only, and no member: it is not complete.
    assert_eq!(
        type_of(&catalog, "Progress.Windows.Form"),
        &serde_json::json!({"name": "Progress.Windows.Form", "not_loaded": 15287, "complete": false})
    );
    assert_eq!(
        type_of(&catalog, "Progress.Data.BindingSource")["not_loaded"],
        15287
    );
}

#[test]
fn the_signatures_keep_modes_extents_and_access() {
    let run = import("signatures", &fixture("types.dump"));
    let catalog = run.json();
    let memptr = type_of(&catalog, "OpenEdge.Core.Memptr");
    assert_eq!(list(memptr, "properties", "Value")[0]["type"], "MEMPTR");
    let external = list(memptr, "properties", "ExternalAllocation")[0];
    assert_eq!(
        (&external["get"], &external["set"]),
        (&Value::from("public"), &Value::from("private"))
    );
    assert_eq!(memptr["constructors"][0]["access"], "protected");
    assert_eq!(
        list(
            type_of(&catalog, "Ccs.Common.Support.ICharacterArrayHolder"),
            "properties",
            "Value"
        )[0]["type"],
        "CHARACTER EXTENT"
    );
    let json = type_of(&catalog, "Progress.Json.ObjectModel.JsonObject");
    assert_eq!(
        list(json, "methods", "GetNames")[0]["returns"],
        "CHARACTER EXTENT"
    );
    assert_eq!(
        list(json, "methods", "GetFixed")[0]["returns"],
        "CHARACTER EXTENT 3"
    );
    let writer = type_of(&catalog, "OpenEdge.Core.Util.AnnotationWriter");
    // A BUFFER parameter has no mode.
    assert_eq!(
        list(writer, "methods", "GetRefName")[0]["params"][0]["mode"],
        "buffer"
    );
    let bind = list(writer, "methods", "Bind")[0];
    assert_eq!(
        bind["params"][0],
        serde_json::json!({"mode": "input", "name": "pData", "type": "DATASET-HANDLE", "bind": true})
    );
    assert_eq!(bind["params"][1]["mode"], "input-output");
    assert_eq!(bind["params"][2]["append"], true);
    assert_eq!(bind["params"][3]["by_reference"], true);
    assert_eq!(
        list(writer, "variables", "Trace")[0]["type"],
        "OpenEdge.Core.Util.AnnotationWriter EXTENT"
    );
    assert_eq!(
        list(writer, "events", "DataRead")[0]["params"][1]["mode"],
        "output"
    );
    assert_eq!(
        type_of(&catalog, "Progress.Lang.Object")["inherits"],
        Value::Null
    );
    assert_eq!(
        type_of(&catalog, "OpenEdge.Net.HTTP.HttpClient")["documented"],
        false
    );
    assert_eq!(type_of(&catalog, "Progress.Lang.Enum")["abstract"], true);
}

#[test]
fn a_malformed_line_is_refused_with_its_line_number() {
    let dump = fixture("types.dump");
    let put = "METHOD\tPutBytes\tPublic\t-\tVoid:-:0\tInput:pmData:Memptr:-:0";
    let value = "PROPERTY\tValue\tPublic\tfinal\tMemptr:-:0\tPublic\t-";
    let cases: [(&str, &str, &str); 13] = [
        (
            put,
            "METHOD\tPutBytes\tPublic\t-\tVoid:-:0",
            "takes 6 fields",
        ),
        (put, "BOGUS\tPutBytes", "is not a line of the dump"),
        (
            put,
            "METHOD\tPutBytes\tPublic\tstatic,sticky\tVoid:-:0\t-",
            "`sticky` is not a flag",
        ),
        (
            put,
            "METHOD\tPutBytes\tPublic\tstatic,static\tVoid:-:0\t-",
            "twice",
        ),
        (
            put,
            "METHOD\tPutBytes\tPrivate\t-\tVoid:-:0\t-",
            "HIDDEN line",
        ),
        (
            put,
            "METHOD\tPutBytes\tPublic\t-\tVoid:-:0\tInput:pmData:Memptr:-:-1",
            "is not an extent",
        ),
        (
            put,
            "METHOD\tPutBytes\tPublic\t-\tVoid:-:0\tInput:pmData:Frob:-:0",
            "is not a data type",
        ),
        (
            put,
            "METHOD\tPutBytes\tPublic\t-\tVoid:-:0\tInput:pmData:Object:-:0",
            "needs its class name",
        ),
        (
            put,
            "METHOD\tPutBytes\tPublic\t-\tVoid:-:0\tInput:pmData:Memptr:Some.Class:0",
            "has no class name",
        ),
        (
            put,
            "METHOD\tPutBytes\tPublic\t-\tVoid:-:0\t:pmData:Memptr:-:0",
            "must be a BUFFER",
        ),
        (
            put,
            "METHOD\tPutBytes\tPublic\t-\tVoid:-:0\tInput,Output:pmData:Memptr:-:0",
            "together",
        ),
        (
            value,
            "PROPERTY\tValue\tPublic\tfinal\tMemptr:-:0\tPublic",
            "takes 7 fields",
        ),
        (
            put,
            "METHOD\tPutBytes\tPublic\t-\tVoid:-:0\tInput:pmData:Object:Progress.Lang.Object<:0",
            "does not start with a class name",
        ),
    ];
    for (index, (from, to, fragment)) in cases.iter().enumerate() {
        let run = import(
            &format!("malformed-{index}"),
            &replace_line(&dump, from, to),
        );
        run.assert_refused(line_number(&dump, from), fragment);
    }
}

#[test]
fn a_structural_defect_is_refused_with_its_line_number() {
    let dump = fixture("types.dump");
    let enum_line = "ENUM\tAll\t1";
    let in_class = "REQUEST\tProgress.Lang.Enum\tplain";
    let enum_in_class = replace_line(&dump, in_class, &format!("{in_class}\n{enum_line}"));
    import("defect-enum-before-type", &enum_in_class).assert_refused(
        line_number(&enum_in_class, in_class) + 1,
        "outside of a TYPE",
    );
    let type_line = "TYPE\tProgress.Lang.Enum\tclass\tabstract\tProgress.Lang.Object";
    let enum_in_type = replace_line(&dump, type_line, &format!("{type_line}\n{enum_line}"));
    import("defect-enum-in-class", &enum_in_type)
        .assert_refused(line_number(&enum_in_type, type_line) + 1, "not an enum");
    let value = "ENUM\tAll\tone";
    import("defect-enum-value", &replace_line(&dump, enum_line, value))
        .assert_refused(line_number(&dump, enum_line), "not an integer");
    let blank = replace_line(&dump, "PROVERSION\t12.8", "PROVERSION\t12.8\n");
    import("defect-blank-line", &blank).assert_refused(4, "is not a line of the dump");
    let twice = replace_line(
        &dump,
        "PROVERSION\t12.8",
        "PROVERSION\t12.8\nPROVERSION\t12.8",
    );
    import("defect-header-twice", &twice).assert_refused(4, "a second `PROVERSION`");
    let request = "REQUEST\tProgress.Lang.Enum\tplain";
    let no_result = replace_line(
        &dump,
        "TYPE\tProgress.Lang.Enum\tclass\tabstract\tProgress.Lang.Object",
        "",
    );
    let no_result = no_result.replace("\n\n", "\n");
    import("defect-no-result", &recount(&no_result))
        .assert_refused(line_number(&no_result, request), "no TYPE or NOTLOADED");
    let renamed = "TYPE\tProgress.Lang.Enums\tclass\tabstract\tProgress.Lang.Object";
    let run = import(
        "defect-answer-name",
        &replace_line(&dump, type_line, renamed),
    );
    run.assert_refused(line_number(&dump, type_line), "answers the request");
    let late = "METHOD\tEarly\tPublic\t-\tVoid:-:0\t-";
    let before = replace_line(
        &dump,
        "PROVERSION\t12.8",
        &format!("PROVERSION\t12.8\n{late}"),
    );
    import("defect-member-first", &before)
        .assert_refused(line_number(&before, late), "outside of a TYPE");
}

#[test]
fn a_dump_with_a_wrong_header_or_end_is_refused() {
    let dump = fixture("types.dump");
    let lines = dump.lines().count();
    // No `END` line: the message names the line after the last one.
    let no_end: String = dump
        .lines()
        .filter(|l| !l.starts_with("END\t"))
        .collect::<Vec<_>>()
        .join("\n")
        + "\n";
    import("end-missing", &no_end).assert_refused(lines, "no END line");
    // A count that is not the number of TYPE lines.
    let wrong = replace_line(&dump, "END\t16", "END\t15");
    import("end-count", &wrong).assert_refused(lines, "END says 15 types");
    // Text after `END`.
    import("end-trailing", &format!("{dump}REQUEST\tX\tplain\n"))
        .assert_refused(lines + 1, "after the END line");
    // The header.
    let headless = dump.replacen("OXABL-REFLECT\t1", "OXABL-REFLECT\t2", 1);
    import("header-version", &headless).assert_refused(1, "does not start with");
    let no_release = replace_line(
        &dump,
        "OPENEDGE\tOpenEdge Release 12.8.9 as of Mon Aug 11 16:51:41 EDT 2025",
        "OPENEDGE\tsomething else",
    );
    import("header-release", &no_release).assert_refused(2, "no `Release");
    let no_version = recount(&dump.replace("PROVERSION\t12.8\n", ""));
    import("header-proversion", &no_version).assert_refused(1, "no PROVERSION");
    import("empty", "").assert_refused(1, "does not start with");
}

#[test]
fn a_type_that_is_reflected_twice_is_refused() {
    let dump = fixture("types.dump");
    // The same type under another spelling and another form: the names fold to one.
    let again = "REQUEST\tprogress.lang.enum\tclosure\nTYPE\tprogress.lang.enum\tclass\tabstract\tProgress.Lang.Object";
    let doubled = recount(&dump.replace("END\t16", &format!("{again}\nEND\t16")));
    let second = line_number(&doubled, "REQUEST\tprogress.lang.enum\tclosure") + 1;
    import("twice", &doubled).assert_refused(second, "reflected twice");
}

#[test]
fn a_refused_dump_leaves_an_existing_catalog_alone() {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("builtin_catalog")
        .join("keep");
    if dir.exists() {
        fs::remove_dir_all(&dir).expect("clean");
    }
    fs::create_dir_all(&dir).expect("make");
    let (input, out) = (dir.join("dump.txt"), dir.join("catalog.json"));
    fs::write(&input, "OXABL-REFLECT\t1\n").expect("write");
    fs::write(&out, "kept\n").expect("write");
    let result = Command::new(BIN)
        .arg("builtin-catalog")
        .arg(&input)
        .arg("--out")
        .arg(&out)
        .output()
        .expect("run");
    assert_eq!(result.status.code(), Some(1));
    assert_eq!(fs::read_to_string(&out).expect("read"), "kept\n");
}

#[test]
fn the_command_needs_a_dump_and_knows_its_options() {
    let run = Command::new(BIN)
        .arg("builtin-catalog")
        .output()
        .expect("run");
    assert_eq!(run.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&run.stderr).contains("needs the path of the dump"));
    let run = Command::new(BIN)
        .args(["builtin-catalog", "x", "--frob"])
        .output()
        .expect("run");
    assert_eq!(run.status.code(), Some(1));
    let run = Command::new(BIN)
        .args(["builtin-catalog", "no-such-dump.txt"])
        .output()
        .expect("run");
    assert_eq!(run.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&run.stderr).contains("no-such-dump.txt"));
}

// The member filter (`docs/design/builtin-catalog.md`, "The filter"). Each dump has the type
// `Progress.Lang.Object`, which every class names, and the groups that the test gives.

const OBJECT_GROUP: &str = "REQUEST\tProgress.Lang.Object\tplain\n\
    TYPE\tProgress.Lang.Object\tclass\tinstantiable\t-\n";

/// A dump of `OBJECT_GROUP` and `groups`, each a block of lines with a `REQUEST` line first.
fn dump_of(groups: &[&str]) -> String {
    let mut text = String::from(
        "OXABL-REFLECT\t1\nOPENEDGE\tOpenEdge Release 12.8.9 as of Mon Aug 11 16:51:41 EDT 2025\n\
         PROVERSION\t12.8\nPROPATH\t,/dlc/tty\n",
    );
    text.push_str(OBJECT_GROUP);
    for group in groups {
        text.push_str(group);
        text.push('\n');
    }
    let types = text.lines().filter(|l| l.starts_with("TYPE\t")).count();
    text.push_str(&format!("END\t{types}\n"));
    text
}

/// A crawl in which each type lists the given method names, and no constructor or other member.
fn crawl_of(pages: &[(&str, &[&str])]) -> Value {
    let mut types = serde_json::Map::new();
    for (name, listed) in pages {
        let methods: Vec<Value> = listed
            .iter()
            .map(|m| serde_json::json!({"name": m}))
            .collect();
        types.insert(
            (*name).to_string(),
            serde_json::json!({
                "kind": "class", "package": "P", "page": "P.html", "methods": methods,
            }),
        );
    }
    serde_json::json!({
        "bundle_ids": [], "version": "12.8", "generated_at": "2026-01-01T00:00:00Z",
        "packages": [], "types": types,
    })
}

fn member_names(t: &Value, key: &str) -> Vec<String> {
    t[key]
        .as_array()
        .expect(key)
        .iter()
        .map(|m| m["name"].as_str().expect("a name").to_string())
        .collect()
}

const OBJECT_PAGE: (&str, &[&str]) = ("Progress.Lang.Object", &[]);

#[test]
fn a_member_stays_when_the_page_of_its_type_lists_its_name() {
    let dump = dump_of(&["REQUEST\tP.Own\tplain\n\
        TYPE\tP.Own\tclass\tinstantiable\tProgress.Lang.Object\n\
        METHOD\tListed\tPublic\t-\tVoid:-:0\t-\n\
        METHOD\tUnlisted\tPublic\t-\tVoid:-:0\t-\n\
        PROPERTY\tAlsoListed\tProtected\t-\tInteger:-:0\tPublic\t-\n\
        PROPERTY\tAlsoUnlisted\tPublic\t-\tInteger:-:0\tPublic\t-"]);
    // The page spells the names in another case.
    let crawl = crawl_of(&[OBJECT_PAGE, ("P.Own", &["listed", "ALSOLISTED"])]);
    let run = import_with("filter-own", &dump, &crawl);
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    let own = type_of(&catalog, "P.Own");
    assert_eq!(member_names(own, "methods"), ["Listed"]);
    assert_eq!(member_names(own, "properties"), ["AlsoListed"]);
    assert!(
        !run.text().contains("Unlisted"),
        "a dropped name is in the file"
    );
}

#[test]
fn a_member_stays_with_all_its_overloads_when_a_supertype_page_lists_its_name() {
    let dump = dump_of(&[
        "REQUEST\tP.Base\tplain\n\
         TYPE\tP.Base\tclass\tinstantiable\tProgress.Lang.Object",
        "REQUEST\tP.IFace\tplain\n\
         TYPE\tP.IFace\tinterface\tabstract\t-",
        "REQUEST\tP.Sub\tplain\n\
         TYPE\tP.Sub\tclass\tinstantiable\tP.Base\n\
         IMPLEMENTS\tP.IFace\n\
         METHOD\tRun\tPublic\t-\tVoid:-:0\t-\n\
         METHOD\tRun\tPublic\t-\tVoid:-:0\tInput:n:Integer:-:0\n\
         METHOD\tPeek\tPublic\t-\tVoid:-:0\t-\n\
         METHOD\tOther\tPublic\t-\tVoid:-:0\t-",
        "REQUEST\tP.Leaf\tplain\n\
         TYPE\tP.Leaf\tclass\tinstantiable\tP.Sub\n\
         METHOD\tRun\tPublic\t-\tVoid:-:0\tInput:s:Character:-:0",
    ]);
    // `Run` is on the page of the class and `Peek` on the page of the interface; the page of
    // `Sub` and of `Leaf` list nothing.
    let crawl = crawl_of(&[
        OBJECT_PAGE,
        ("P.Base", &["Run"]),
        ("P.IFace", &["Peek"]),
        ("P.Sub", &[]),
        ("P.Leaf", &[]),
    ]);
    let run = import_with("filter-super", &dump, &crawl);
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    let sub = type_of(&catalog, "P.Sub");
    assert_eq!(member_names(sub, "methods"), ["Peek", "Run", "Run"]);
    let leaf = type_of(&catalog, "P.Leaf");
    assert_eq!(
        member_names(leaf, "methods"),
        ["Run"],
        "a supertype two levels up"
    );
}

#[test]
fn the_constructors_of_a_documented_type_stay_and_those_of_a_type_with_no_page_do_not() {
    let dump = dump_of(&[
        "REQUEST\tP.Made\tplain\n\
         TYPE\tP.Made\tclass\tinstantiable\tProgress.Lang.Object\n\
         CONSTRUCTOR\tPublic\t-\n\
         CONSTRUCTOR\tProtected\tInput:n:Integer:-:0",
        "REQUEST\tP.Named\tclosure\n\
         TYPE\tP.Named\tclass\tinstantiable\tProgress.Lang.Object\n\
         CONSTRUCTOR\tPublic\t-",
    ]);
    // The method of `Progress.Lang.Object` names `P.Named`, so the closure holds it.
    let dump = dump.replace(
        "TYPE\tProgress.Lang.Object\tclass\tinstantiable\t-\n",
        "TYPE\tProgress.Lang.Object\tclass\tinstantiable\t-\n\
         METHOD\tMake\tPublic\t-\tObject:P.Named:0\t-\n",
    );
    let crawl = crawl_of(&[("Progress.Lang.Object", &["Make"]), ("P.Made", &[])]);
    let run = import_with("filter-ctor", &dump, &crawl);
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    let made = type_of(&catalog, "P.Made");
    let access: Vec<&str> = made["constructors"]
        .as_array()
        .unwrap()
        .iter()
        .map(|c| c["access"].as_str().unwrap())
        .collect();
    assert_eq!(access, ["public", "protected"]);
    let named = type_of(&catalog, "P.Named");
    assert_eq!(named["documented"], false);
    assert!(named["constructors"].as_array().unwrap().is_empty());
}

#[test]
fn the_values_and_the_implicit_members_of_a_documented_enum_stay() {
    let dump = dump_of(&[
        "REQUEST\tP.Color\tplain\n\
         TYPE\tP.Color\tenum\tfinal,statics\tProgress.Lang.Object\n\
         ENUM\tRed\t1\n\
         ENUM\tBlue\t2\n\
         METHOD\tGetEnum\tPublic\tstatic\tObject:P.Color:0\tInput:v:Int64:-:0\n\
         METHOD\tGetEnum\tPublic\tstatic\tObject:P.Color:0\tInput:v:Character:-:0\n\
         METHOD\tSetFlag\tPublic\t-\tObject:P.Color:0\tInput:v:Object:P.Color:0\n\
         METHOD\tExtra\tPublic\t-\tVoid:-:0\t-",
        "REQUEST\tP.Bits\tplain\n\
         TYPE\tP.Bits\tenum\tfinal,flagsenum,statics\tProgress.Lang.Object\n\
         ENUM\tA\t1\n\
         METHOD\tGetEnum\tPublic\tstatic\tObject:P.Bits:0\tInput:v:Int64:-:0\n\
         METHOD\tSetFlag\tPublic\t-\tObject:P.Bits:0\tInput:v:Object:P.Bits:0\n\
         METHOD\tUnsetFlag\tPublic\t-\tObject:P.Bits:0\tInput:v:Object:P.Bits:0\n\
         METHOD\tToggleFlag\tPublic\t-\tObject:P.Bits:0\tInput:v:Object:P.Bits:0\n\
         METHOD\tExtra\tPublic\t-\tVoid:-:0\t-",
        // A class is no enum: its method of that name is not implicit.
        "REQUEST\tP.Klass\tplain\n\
         TYPE\tP.Klass\tclass\tinstantiable\tProgress.Lang.Object\n\
         METHOD\tGetEnum\tPublic\t-\tVoid:-:0\t-",
    ]);
    let crawl = crawl_of(&[
        OBJECT_PAGE,
        ("P.Color", &[]),
        ("P.Bits", &[]),
        ("P.Klass", &[]),
    ]);
    let run = import_with("filter-enum", &dump, &crawl);
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    let color = type_of(&catalog, "P.Color");
    assert_eq!(member_names(color, "enum"), ["Red", "Blue"]);
    // `SetFlag` is the member of a flags enum only.
    assert_eq!(member_names(color, "methods"), ["GetEnum", "GetEnum"]);
    let bits = type_of(&catalog, "P.Bits");
    assert_eq!(member_names(bits, "enum"), ["A"]);
    assert_eq!(
        member_names(bits, "methods"),
        ["GetEnum", "SetFlag", "ToggleFlag", "UnsetFlag"]
    );
    assert!(member_names(type_of(&catalog, "P.Klass"), "methods").is_empty());
}

#[test]
fn a_type_with_a_dropped_member_or_a_supertype_with_one_is_not_complete() {
    let dump = dump_of(&[
        "REQUEST\tP.Gap\tplain\n\
         TYPE\tP.Gap\tclass\tinstantiable\tProgress.Lang.Object\n\
         METHOD\tShown\tPublic\t-\tVoid:-:0\t-\n\
         PROPERTY\tSecret\tProtected\t-\tInteger:-:0\tPublic\t-",
        "REQUEST\tP.UnderGap\tplain\n\
         TYPE\tP.UnderGap\tclass\tinstantiable\tP.Gap\n\
         METHOD\tAlso\tPublic\t-\tVoid:-:0\t-",
        "REQUEST\tP.IGap\tplain\n\
         TYPE\tP.IGap\tinterface\tabstract\t-\n\
         VARIABLE\tHidden\tProtected\t-\tInteger:-:0",
        "REQUEST\tP.Implements\tplain\n\
         TYPE\tP.Implements\tclass\tinstantiable\tProgress.Lang.Object\n\
         IMPLEMENTS\tP.IGap",
        "REQUEST\tP.Clean\tplain\n\
         TYPE\tP.Clean\tclass\tinstantiable\tProgress.Lang.Object\n\
         METHOD\tShown\tPublic\t-\tVoid:-:0\t-",
        "REQUEST\tP.UnderClean\tplain\n\
         TYPE\tP.UnderClean\tclass\tinstantiable\tP.Clean",
        "REQUEST\tP.Absent\tplain\n\
         NOTLOADED\tP.Absent\t15287",
        "REQUEST\tP.UnderAbsent\tplain\n\
         TYPE\tP.UnderAbsent\tclass\tinstantiable\tProgress.Lang.Object\n\
         IMPLEMENTS\tP.Absent",
    ]);
    let crawl = crawl_of(&[
        OBJECT_PAGE,
        ("P.Gap", &["Shown", "Also"]),
        ("P.UnderGap", &["Also"]),
        ("P.IGap", &[]),
        ("P.Implements", &[]),
        ("P.Clean", &["Shown"]),
        ("P.UnderClean", &[]),
        ("P.Absent", &[]),
        ("P.UnderAbsent", &[]),
    ]);
    let run = import_with("filter-complete", &dump, &crawl);
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    let complete = |name: &str| type_of(&catalog, name)["complete"].as_bool().unwrap();
    assert!(complete("Progress.Lang.Object"));
    assert!(complete("P.Clean"));
    assert!(complete("P.UnderClean"), "a subtype of a complete type");
    assert!(!complete("P.Gap"), "a dropped protected property");
    assert!(
        !complete("P.UnderGap"),
        "a subtype of a type with a dropped member"
    );
    assert!(!complete("P.IGap"), "a dropped variable");
    assert!(
        !complete("P.Implements"),
        "an interface with a dropped member"
    );
    assert!(!complete("P.Absent"), "a type that does not load");
    assert!(
        !complete("P.UnderAbsent"),
        "a type whose supertype does not load"
    );
    assert!(
        run.stdout.contains("dropped 2 public or protected members"),
        "{}",
        run.stdout
    );
}

#[test]
fn a_type_that_no_page_documents_keeps_no_member_and_is_not_complete() {
    // `P.Named` is on the list of the dump, and the crawl has no page for it.
    let dump = dump_of(&[
        "REQUEST\tP.Named\tplain\n\
        TYPE\tP.Named\tclass\tinstantiable\tProgress.Lang.Object\n\
        CONSTRUCTOR\tPublic\t-\n\
        METHOD\tListed\tPublic\t-\tVoid:-:0\t-",
        // No member to drop: the type is still not complete, because no page documents it.
        "REQUEST\tP.Empty\tplain\n\
         TYPE\tP.Empty\tclass\tabstract\tProgress.Lang.Object",
    ]);
    let run = import_with("filter-no-page", &dump, &crawl_of(&[OBJECT_PAGE]));
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    let named = type_of(&catalog, "P.Named");
    assert_eq!(named["documented"], false);
    assert_eq!(named["complete"], false);
    assert!(named["methods"].as_array().unwrap().is_empty());
    assert!(named["constructors"].as_array().unwrap().is_empty());
    assert_eq!(type_of(&catalog, "P.Empty")["complete"], false);
}

#[test]
fn a_private_member_and_an_unlisted_one_are_counted_and_never_written() {
    let dump = dump_of(&["REQUEST\tP.Own\tplain\n\
        TYPE\tP.Own\tclass\tinstantiable\tProgress.Lang.Object\n\
        METHOD\tListed\tPublic\t-\tVoid:-:0\t-\n\
        METHOD\tNobodyListsThis\tPublic\t-\tVoid:-:0\t-\n\
        HIDDEN\tmethod\tPrivateThing\tPrivate\n\
        HIDDEN\tvariable\tPackageThing\tPackage-Private\n\
        HIDDEN\tconstructor\tOwn\tPackage-Protected"]);
    let crawl = crawl_of(&[OBJECT_PAGE, ("P.Own", &["Listed"])]);
    let run = import_with("filter-private", &dump, &crawl);
    assert!(run.ok(), "{}", run.stderr);
    let text = run.text();
    for name in [
        "NobodyListsThis",
        "PrivateThing",
        "PackageThing",
        "private",
        "package",
    ] {
        assert!(!text.contains(name), "the catalog holds `{name}`");
    }
    assert!(!text.contains("\"hidden\""));
    for t in run.json()["types"].as_array().unwrap() {
        assert!(t.get("hidden").is_none());
    }
    // The counts go to stdout and never name a member.
    assert!(
        run.stdout.contains("dropped 1 public or protected members that no page lists and 3 private or package members"),
        "{}",
        run.stdout
    );
    for name in ["NobodyListsThis", "PrivateThing", "PackageThing"] {
        assert!(!run.stdout.contains(name) && !run.stderr.contains(name));
    }
}

#[test]
fn a_net_supertype_and_net_types_are_written_and_the_type_is_not_complete() {
    let dump = dump_of(&[
        "REQUEST\tP.Form\tplain\n\
         TYPE\tP.Form\tclass\tinstantiable\tSystem.Windows.Forms.Form\n\
         IMPLEMENTS\tSystem.IDisposable\n\
         IMPLEMENTS\tSystem.Windows.Forms.UnsafeNativeMethods+IOleControl\n\
         METHOD\tShow\tPublic\t-\tObject:System.Type:0\t\
         Input:sizes:Object:System.Int32:?",
        "REQUEST\tP.Kid\tplain\n\
         TYPE\tP.Kid\tclass\tinstantiable\tP.Form",
        "REQUEST\tP.Plain\tplain\n\
         TYPE\tP.Plain\tclass\tinstantiable\tProgress.Lang.Object",
    ]);
    let crawl = crawl_of(&[
        OBJECT_PAGE,
        ("P.Form", &["Show"]),
        ("P.Kid", &[]),
        ("P.Plain", &[]),
    ]);
    let run = import_with("net-super", &dump, &crawl);
    assert!(run.ok(), "{}", run.stderr);
    let catalog = run.json();
    let form = type_of(&catalog, "P.Form");
    assert_eq!(form["inherits"], "System.Windows.Forms.Form");
    assert_eq!(
        strings(&form["implements"]),
        [
            "System.IDisposable",
            "System.Windows.Forms.UnsafeNativeMethods+IOleControl"
        ]
    );
    assert_eq!(form["methods"][0]["returns"], "System.Type");
    assert_eq!(
        form["methods"][0]["params"][0]["type"],
        "System.Int32 EXTENT"
    );
    assert_eq!(form["complete"], false, "the .NET members are not shipped");
    assert_eq!(type_of(&catalog, "P.Kid")["complete"], false);
    assert_eq!(type_of(&catalog, "P.Plain")["complete"], true);
}

/// Run the import again on the catalog of `first`, with the extra arguments.
fn import_into(first: &Run, dump: &str, crawl: &Value, extra: &[&str]) -> Run {
    let dir = first.out.parent().expect("a directory");
    let input = dir.join("dump-again.txt");
    let crawl_path = dir.join("crawl-again.json");
    fs::write(&input, dump).expect("write the dump");
    fs::write(&crawl_path, crawl.to_string()).expect("write the crawl");
    let result = Command::new(BIN)
        .arg("builtin-catalog")
        .arg(&input)
        .arg("--out")
        .arg(&first.out)
        .arg("--crawl")
        .arg(&crawl_path)
        .args(extra)
        .output()
        .expect("run oxabl-codegen");
    Run {
        code: result.status.code(),
        stdout: String::from_utf8_lossy(&result.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&result.stderr).into_owned(),
        out: first.out.clone(),
    }
}

const HERE_BASE: &str = "REQUEST\tP.Here\tplain\n\
     TYPE\tP.Here\tclass\tinstantiable\tProgress.Lang.Object\n\
     METHOD\tFromBase\tPublic\t-\tVoid:-:0\t-";
const HERE_OTHER: &str = "REQUEST\tP.Here\tplain\n\
     TYPE\tP.Here\tclass\tinstantiable\tProgress.Lang.Object\n\
     METHOD\tFromOther\tPublic\t-\tVoid:-:0\t-";
const GUI_ABSENT: &str = "REQUEST\tP.Gui\tplain\nNOTLOADED\tP.Gui\t15287";
const GUI_LOADED: &str = "REQUEST\tP.Gui\tplain\n\
     TYPE\tP.Gui\tclass\tinstantiable\tP.Helper\n\
     METHOD\tShow\tPublic\t-\tVoid:-:0\t-";
const HELPER: &str = "REQUEST\tP.Helper\tclosure\n\
     TYPE\tP.Helper\tclass\tinstantiable\tProgress.Lang.Object";
const NOWHERE: &str = "REQUEST\tP.Nowhere\tplain\nNOTLOADED\tP.Nowhere\t15287";

fn source_crawl() -> Value {
    crawl_of(&[
        OBJECT_PAGE,
        ("P.Here", &["FromBase", "FromOther"]),
        ("P.Gui", &["Show"]),
        ("P.Nowhere", &[]),
    ])
}

/// The release of the other installation.
fn other_dump(groups: &[&str]) -> String {
    dump_of(groups).replace(
        "OpenEdge Release 12.8.9 as of Mon Aug 11 16:51:41 EDT 2025",
        "OpenEdge Release 12.8 as of Thu Dec 21 10:17:00 EST 2023",
    )
}

#[test]
fn a_named_source_adds_what_it_loads_and_keeps_the_types_of_the_base() {
    let crawl = source_crawl();
    let base = import_with(
        "source-add",
        &dump_of(&[HERE_BASE, GUI_ABSENT, NOWHERE]),
        &crawl,
    );
    assert!(base.ok(), "{}", base.stderr);
    let other = other_dump(&[HERE_OTHER, GUI_LOADED, NOWHERE, HELPER]);
    let merged = import_into(&base, &other, &crawl, &["--source", "windows-gui"]);
    assert!(merged.ok(), "{}", merged.stderr);
    let catalog = merged.json();
    assert_eq!(catalog["openedge"], "12.8.9");
    assert_eq!(catalog["sources"]["windows-gui"]["openedge"], "12.8");
    let here = type_of(&catalog, "P.Here");
    assert_eq!(member_names(here, "methods"), ["FromBase"]);
    assert!(here.get("source").is_none());
    let gui = type_of(&catalog, "P.Gui");
    assert_eq!(gui["source"], "windows-gui");
    assert_eq!(member_names(gui, "methods"), ["Show"]);
    assert_eq!(type_of(&catalog, "P.Helper")["source"], "windows-gui");
    let nowhere = type_of(&catalog, "P.Nowhere");
    assert_eq!(nowhere["not_loaded"], 15287);
    assert_eq!(strings(&nowhere["tried"]), ["windows-gui"]);

    // The merge of the same dump again changes nothing.
    let text = merged.text();
    let again = import_into(&merged, &other, &crawl, &["--source", "windows-gui"]);
    assert!(again.ok(), "{}", again.stderr);
    assert_eq!(again.text(), text);
}

#[test]
fn a_base_run_keeps_the_types_of_the_other_sources_that_it_does_not_load() {
    let crawl = source_crawl();
    let dump = dump_of(&[HERE_BASE, GUI_ABSENT, NOWHERE]);
    let base = import_with("source-keep", &dump, &crawl);
    assert!(base.ok(), "{}", base.stderr);
    let other = other_dump(&[HERE_OTHER, GUI_LOADED, NOWHERE, HELPER]);
    let merged = import_into(&base, &other, &crawl, &["--source", "windows-gui"]);
    assert!(merged.ok(), "{}", merged.stderr);
    let text = merged.text();

    let again = import_into(&merged, &dump, &crawl, &[]);
    assert!(again.ok(), "{}", again.stderr);
    assert_eq!(again.text(), text);

    // A type that the base now loads has the facts of the base.
    let loads = dump_of(&[HERE_BASE, GUI_LOADED, NOWHERE, HELPER]);
    let newer = import_into(&merged, &loads, &crawl, &[]);
    assert!(newer.ok(), "{}", newer.stderr);
    let catalog = newer.json();
    assert!(type_of(&catalog, "P.Gui").get("source").is_none());
    assert!(type_of(&catalog, "P.Helper").get("source").is_none());
    assert_eq!(
        strings(&type_of(&catalog, "P.Nowhere")["tried"]),
        ["windows-gui"]
    );
}

#[test]
fn a_named_source_needs_a_catalog_of_the_same_version() {
    let crawl = source_crawl();
    let dump = dump_of(&[HERE_BASE, GUI_ABSENT, NOWHERE]);
    let base = import_with("source-version", &dump, &crawl);
    assert!(base.ok(), "{}", base.stderr);
    let text = base.text();

    let other = other_dump(&[HERE_OTHER, GUI_LOADED, NOWHERE, HELPER])
        .replace("PROVERSION\t12.8", "PROVERSION\t13.0");
    let refused = import_into(&base, &other, &crawl, &["--source", "windows-gui"]);
    assert_eq!(refused.code, Some(1));
    assert!(refused.stderr.contains("13.0"), "{}", refused.stderr);
    assert_eq!(refused.text(), text);

    let bad_name = import_into(&base, &dump, &crawl, &["--source", "a b"]);
    assert_eq!(bad_name.code, Some(1));
    assert!(bad_name.stderr.contains("`a b`"), "{}", bad_name.stderr);

    fs::remove_file(&base.out).expect("remove the catalog");
    let missing = import_into(&base, &dump, &crawl, &["--source", "windows-gui"]);
    assert_eq!(missing.code, Some(1));
    assert!(!missing.out.exists());
}

#[test]
fn a_dump_with_windows_line_ends_gives_the_same_bytes() {
    let crawl = source_crawl();
    let dump = dump_of(&[HERE_BASE, GUI_ABSENT, NOWHERE]);
    let unix = import_with("line-ends-lf", &dump, &crawl);
    let windows = import_with("line-ends-crlf", &dump.replace('\n', "\r\n"), &crawl);
    assert!(unix.ok() && windows.ok(), "{}", windows.stderr);
    assert_eq!(windows.text(), unix.text());
}
