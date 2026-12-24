//! Forms that OpenEdge accepts and that `oxabl check` must read without a
//! finding, and what it must still see inside them.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

/// The findings of `check` for `source`, as `line CODE message`.
fn findings(source: &str) -> Vec<String> {
    findings_of("t.p", source)
}

fn findings_of(file: &str, source: &str) -> Vec<String> {
    findings_in(&[], file, source)
}

/// As [`findings_of`], with the files of a project beside the source.
fn findings_in(project: &[(&str, &str)], file: &str, source: &str) -> Vec<String> {
    let tmp = TempDir::new().unwrap();
    for (name, text) in project {
        fs::write(tmp.path().join(name), text).unwrap();
    }
    fs::write(tmp.path().join(file), source).unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["check", "--json", "--no-format", file])
        .output()
        .unwrap();
    let report: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert!(
        report["failures"].as_array().is_some_and(|f| f.is_empty()),
        "{report}"
    );
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            format!(
                "{} {} {}",
                d["start"]["line"],
                d["code"].as_str().unwrap(),
                d["message"].as_str().unwrap()
            )
        })
        .collect()
}

#[track_caller]
fn no_findings(source: &str) {
    let found = findings(source);
    assert!(found.is_empty(), "{source}\n{found:#?}");
}

#[test]
fn message_reads_its_title_and_its_window() {
    no_findings(
        "define variable cTitle as character no-undo.\n\
         define variable lAnswer as logical no-undo.\n\
         define variable hWin as handle no-undo.\n\
         cTitle = \"Confirm\".\n\
         if true then\n\
         \x20 message \"Continue?\" view-as alert-box question buttons yes-no title cTitle update lAnswer in window hWin.\n\
         else\n\
         \x20 lAnswer = false.\n\
         message lAnswer.\n",
    );
    for tail in [
        "in window hWin",
        "view-as alert-box in window hWin",
        "view-as alert-box title \"x\" in window hWin",
        "set lAnswer format \"yes/no\" in window hWin:handle",
    ] {
        no_findings(&format!(
            "define variable lAnswer as logical no-undo.\n\
             define variable hWin as handle no-undo.\n\
             lAnswer = true.\n\
             message lAnswer {tail}.\n\
             message lAnswer.\n"
        ));
    }
}

#[test]
fn the_window_state_constants_are_values() {
    no_findings(
        "define variable hWin as handle no-undo.\n\
         hWin = current-window.\n\
         if hWin:window-state = window-minimized\n\
         \x20 or hWin:window-state = WINDOW-MAXIM\n\
         \x20 or hWin:window-state = window-normal then\n\
         \x20 hWin:window-state = window-maximized.\n",
    );
}

#[test]
fn the_command_line_of_through_is_text_except_value() {
    for statement in [
        "input through tty no-echo",
        "input through who am i",
        "input through asbman -NAME value(cName) -QUERY",
        "output through lpr -P printer",
        "input-output through myprog -x unbuffered no-echo no-map",
        "input stream s through ls -l ./a/b.txt",
        "output stream s through sort > out.txt",
        "input through date +%Z convert target \"utf-8\" source cName",
        "input through value(cName) -l",
        "output through value(cName) paged",
    ] {
        no_findings(&format!(
            "define variable cName as character no-undo.\n\
             define stream s.\n\
             cName = \"x\".\n\
             {statement}.\n\
             input close.\n\
             message cName.\n"
        ));
    }
}

/// The program name of the command line is no read of the variable with that name.
#[test]
fn through_does_not_read_the_program_name() {
    let found = findings(
        "define variable tty as character no-undo.\n\
         input through tty.\n\
         input close.\n",
    );
    assert_eq!(found, ["1 LINT0002 unused variable `tty`"]);
}

#[test]
fn system_help_is_a_statement() {
    no_findings(
        "define variable iContext as integer no-undo.\n\
         iContext = 2.\n\
         system-help file-info:full-pathname contents.\n\
         system-help file-info:full-pathname context iContext.\n\
         SYSTEM-HELP file-info:full-pathname position maximize.\n",
    );
}

/// `system-help` is not a reserved word, so it stays a name. The value assigned
/// to it is read like any other, which a skipped statement would not do.
#[test]
fn system_help_stays_a_name() {
    let found = findings(
        "define variable system-help as integer no-undo.\n\
         system-help = missing.\n\
         message system-help.\n",
    );
    assert_eq!(found, ["2 LINT0001 undefined symbol `missing`"]);
}

#[test]
fn an_abbreviated_lock_mode_is_no_variable() {
    no_findings(
        "define variable hQuery as handle no-undo.\n\
         hQuery:get-first(exclusive).\n\
         hQuery:get-next(share, no-wait).\n\
         hQuery:get-prev(EXCLUSIVE-L).\n\
         hQuery:get-last(share-loc).\n\
         hQuery:get-current(exclusive-lock).\n",
    );
}

/// A word shorter than the shortest abbreviation is an ordinary name.
#[test]
fn a_word_short_of_a_lock_mode_is_still_a_name() {
    let found = findings(
        "define variable hQuery as handle no-undo.\n\
         hQuery:get-first(exclusiv).\n",
    );
    assert_eq!(found, ["2 LINT0001 undefined symbol `exclusiv`"]);
}

#[test]
fn an_ocx_event_procedure_has_a_name_of_three_parts() {
    no_findings(
        "procedure CtrlFrame.PSTimer.Tick:\n\
         \x20 message \"tick\".\n\
         end procedure.\n\
         procedure CtrlFrame.TreeView.NodeClick .\n\
         \x20 define input parameter hNode as com-handle no-undo.\n\
         \x20 message hNode:Text.\n\
         end procedure.\n",
    );
}

/// The `ON` entries of a definition's `TRIGGERS` phrase are statements, so what
/// they use is checked, and `END [TRIGGERS]` closes the phrase and not the block
/// that holds the definition.
#[test]
fn a_definition_takes_a_trigger_phrase() {
    let found = findings(
        "define variable cState as character no-undo view-as fill-in\n\
         \x20 triggers:\n\
         \x20   on leave message cState.\n\
         \x20   on choose anywhere do:\n\
         \x20     message inTrigger.\n\
         \x20   end.\n\
         \x20 end.\n\
         define button bEmpty triggers: end triggers.\n\
         define sub-menu smFile\n\
         \x20 menu-item miOpen label \"Open\"\n\
         \x20   triggers:\n\
         \x20     on choose do: message \"open\". end.\n\
         \x20   end triggers\n\
         \x20 menu-item miClose label \"Close\"\n\
         \x20   triggers:\n\
         \x20     on choose do: message inSecond. end.\n\
         \x20   end triggers\n\
         \x20 menu-item miExit label \"Exit\".\n\
         do:\n\
         \x20 define rectangle rOuter triggers:\n\
         \x20   on mouse-select-click do: message \"r\". end.\n\
         \x20 end triggers.\n\
         \x20 define variable lLocal as logical no-undo.\n\
         \x20 lLocal = true.\n\
         \x20 message lLocal.\n\
         end.\n\
         message inBlock.\n",
    );
    assert_eq!(
        found,
        [
            "5 LINT0001 undefined symbol `inTrigger`",
            "16 LINT0001 undefined symbol `inSecond`",
            "27 LINT0001 undefined symbol `inBlock`",
        ]
    );
}

#[test]
fn format_keeps_the_lines_of_a_definition_trigger_phrase() {
    let source = "DO:\n\
                  \x20   DEFINE BUTTON b\n\
                  \x20        LABEL \"x\"\n\
                  \x20        TRIGGERS:\n\
                  \x20          ON CHOOSE DO:\n\
                  \x20             MESSAGE \"x\".\n\
                  \x20          END.\n\
                  \x20          ON ENTRY DO:\n\
                  \x20             MESSAGE \"y\".\n\
                  \x20          END.\n\
                  \x20        END TRIGGERS.\n\
                  \x20   MESSAGE \"after\".\n\
                  END.\n";
    let tmp = TempDir::new().unwrap();
    let path = tmp.path().join("t.p");
    fs::write(&path, source).unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["format", "t.p"])
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(fs::read_to_string(&path).unwrap(), source);
}

/// `class_text` is the class `t`, which gives no finding.
#[track_caller]
fn no_findings_in_class(class_text: &str) {
    let found = findings_of("t.cls", class_text);
    assert!(found.is_empty(), "{class_text}\n{found:#?}");
}

/// The options of a property stand in any order. A parser that reads one order
/// only loses the accessors and closes the class at `END GET.`.
#[test]
fn a_property_takes_its_options_in_any_order() {
    for options in [
        "extent 2 no-undo",
        "no-undo extent 2",
        "extent no-undo",
        "no-undo extent",
        "initial \"a\" extent 2",
        "no-undo extent 2 initial [\"a\", \"b\"]",
        "serialize-name \"a\" no-undo extent 2",
        "no-undo serialize-name \"a\" initial \"a\"",
    ] {
        no_findings_in_class(&format!(
            "class t:\n\
             \x20 define public property pValue as character {options} get. set.\n\
             \x20 define private variable cLater as character no-undo.\n\
             \x20 method public void m():\n\
             \x20   cLater = \"x\".\n\
             \x20   message cLater.\n\
             \x20 end method.\n\
             end class.\n"
        ));
    }
}

/// `LABEL` is no option of a property, so the text is still a finding.
#[test]
fn a_property_takes_no_label() {
    let found = findings_of(
        "t.cls",
        "class t:\n\
         \x20 define public property pValue as character no-undo label \"a\" get. set.\n\
         end class.\n",
    );
    assert!(!found.is_empty(), "{found:#?}");
}

/// The getter of an array property takes the index as a parameter.
#[test]
fn an_indexed_getter_declares_its_parameter() {
    for parameter in ["input piAt as integer", "piAt as integer"] {
        no_findings_in_class(&format!(
            "class t:\n\
             \x20 define public property pValue as character no-undo extent 3\n\
             \x20   get({parameter}): message piAt. return string(piAt). end get.\n\
             \x20   set(input pcValue as character, input piTo as integer):\n\
             \x20     message pcValue piTo.\n\
             \x20   end set.\n\
             end class.\n"
        ));
    }
}

/// The parameter of a getter is visible in the getter only.
#[test]
fn the_parameter_of_a_getter_stays_in_the_getter() {
    let found = findings_of(
        "t.cls",
        "class t:\n\
         \x20 define public property pValue as character no-undo extent 3\n\
         \x20   get(input piAt as integer): return string(piAt) + string(inGet). end get.\n\
         \x20   set(input pcValue as character, input piAt as integer):\n\
         \x20     message pcValue piAt.\n\
         \x20   end set.\n\
         \x20 define public property pOther as character no-undo extent 3\n\
         \x20   get(input piKey as integer): return string(piKey). end get.\n\
         \x20   set: message piKey. end set.\n\
         \x20 method public void m():\n\
         \x20   message piKey.\n\
         \x20 end method.\n\
         end class.\n",
    );
    assert_eq!(
        found,
        [
            "3 LINT0001 undefined symbol `inGet`",
            "9 LINT0001 undefined symbol `piKey`",
            "11 LINT0001 undefined symbol `piKey`",
        ]
    );
}

/// A parameter of a getter that nothing reads is unused, as one of a setter is.
#[test]
fn an_unused_parameter_of_a_getter_is_a_finding() {
    let found = findings_of(
        "t.cls",
        "class t:\n\
         \x20 define public property pValue as character no-undo extent 3\n\
         \x20   get(input piAt as integer): return \"a\". end get.\n\
         \x20   set(input pcValue as character, input piTo as integer):\n\
         \x20     message pcValue piTo.\n\
         \x20   end set.\n\
         end class.\n",
    );
    assert_eq!(found, ["3 LINT0002 unused parameter `piAt`"]);
}

/// A temp-table, a second buffer of it and an index, for the record phrases.
const TABLES: &str = "define temp-table tt no-undo field f1 as integer index ix f1.\n\
                      define buffer b for tt.\n";

/// `TABLE-SCAN` is an option of a record phrase of `EACH`, at any place among
/// the other options.
#[test]
fn table_scan_stands_anywhere_among_the_options_of_each() {
    for statement in [
        "for each tt table-scan: end.",
        "for each tt no-lock table-scan: end.",
        "for each tt table-scan no-lock: end.",
        "for each tt table-scan where tt.f1 > 0: end.",
        "for each tt table-scan by tt.f1: end.",
        "for each tt table-scan transaction: end.",
        "for each tt no-prefetch table-scan: end.",
        "for each tt, each b table-scan no-lock: end.",
        "for first tt, each b table-scan: end.",
        "repeat preselect each tt table-scan: end.",
        "do preselect each tt no-lock table-scan where tt.f1 > 0: end.",
    ] {
        no_findings(&format!("{TABLES}{statement}\n"));
    }
}

/// The compiler refuses the word on every other record phrase, and a second one.
#[test]
fn table_scan_outside_a_phrase_of_each_is_a_finding() {
    for statement in [
        "find first tt table-scan.",
        "for first tt table-scan: end.",
        "for last tt table-scan: end.",
        "for each tt table-scan table-scan: end.",
        "repeat preselect first tt table-scan: end.",
        "if can-find(first tt table-scan) then.",
    ] {
        let found = findings(&format!("{TABLES}{statement}\n"));
        assert!(!found.is_empty(), "{statement}");
    }
}

/// `IMPORT` and `EXPORT` take a record. With no schema loaded, a name that
/// nothing declares may be a table, as in `FIND`.
#[test]
fn import_and_export_of_a_record_need_no_schema() {
    for statement in [
        "import customer.",
        "import customer no-error.",
        "import customer except name.",
        "export customer.",
        "export delimiter \",\" customer.",
        "define stream s. export stream s delimiter \",\" customer.",
        "define stream s. import stream s customer.",
    ] {
        no_findings(&format!("{statement}\n"));
    }
}

/// A list of names is a list of fields or variables, and a loaded schema says
/// which names are tables.
#[test]
fn import_and_export_of_an_unknown_name_is_a_finding() {
    for statement in ["import iOne iTwo.", "export iOne iTwo."] {
        let found = findings(&format!("{statement}\n"));
        assert_eq!(found.len(), 2, "{statement} {found:#?}");
    }

    let project = [
        (
            "oxabl.toml",
            "[workspace]\nname = \"t\"\n[workspace.schema]\nfiles = [\"a.df\"]\n",
        ),
        (
            "a.df",
            "ADD TABLE \"customer\"\n  DUMP-NAME \"customer\"\n\n\
             ADD FIELD \"name\" OF \"customer\" AS character\n  ORDER 10\n\n",
        ),
    ];
    let found = findings_in(&project, "t.p", "import customer.\nexport nothere.\n");
    assert_eq!(found, ["2 LINT0001 undefined symbol `nothere`"]);
}

/// `PRINTER` after `TO` is the device, even with a variable of that name.
#[test]
fn output_to_printer_names_the_device() {
    for statement in [
        "output to printer.",
        "output to printer lp0.",
        "define stream s. output stream s to printer binary no-echo.",
        "output to printer value(session:printer-name) num-copies 2 landscape.",
    ] {
        no_findings(&format!("{statement}\n"));
    }
    let found = findings("define variable printer as integer no-undo.\noutput to printer.\n");
    assert_eq!(found, ["1 LINT0002 unused variable `printer`"]);
    let found = findings("message printer.\n");
    assert_eq!(found, ["1 LINT0001 undefined symbol `printer`"]);
}

const MENUS: &str = "define sub-menu sm menu-item mi label \"a\".\n\
                     define menu mb menubar sub-menu sm.\n\
                     define variable h as handle no-undo.\n";

/// `MENU`, `SUB-MENU` and `MENU-ITEM` say what kind of widget a name is.
#[test]
fn a_menu_widget_stands_with_its_type() {
    for statement in [
        "h = menu mb:handle.",
        "h = sub-menu sm:handle in menu mb.",
        "h = menu-item mi:handle in sub-menu sm.",
        "menu-item mi:sensitive in menu mb = false.",
        "assign menu-item mi:sensitive in menu mb = false.",
        "if h = menu mb:handle then h = ?.",
        "message menu mb:handle menu-item mi:checked in menu mb.",
    ] {
        no_findings(&format!("{MENUS}{statement}\nmessage h.\n"));
    }
    no_findings(
        "define variable menu as handle no-undo.\n\
         define variable menu-item as integer no-undo.\n\
         run p.p in menu (menu-item).\n",
    );
}

/// `WAIT` is a spelling of `WAIT-FOR`, and a variable may have that name.
#[test]
fn wait_is_a_spelling_of_wait_for() {
    let button = "define button bt.\ndefine frame fr bt.\n";
    for statement in ["wait \"choose\" of bt.", "wait choose of bt pause 1."] {
        no_findings(&format!("{button}{statement}\n"));
    }
    no_findings("define variable wait as integer no-undo.\nwait = wait + 1.\n");
    for statement in ["wai \"choose\" of bt.", "wait-f \"choose\" of bt."] {
        let found = findings(&format!("{button}{statement}\n"));
        assert!(!found.is_empty(), "{statement}");
    }
}

/// The aggregate phrase of `DISPLAY` is no argument list and no value of its
/// own.
#[test]
fn display_reads_an_aggregate_phrase() {
    let head = "define temp-table tt no-undo field f1 as integer field f2 as character \
                field f3 as integer extent 3.\ndefine variable v as integer no-undo.\nmessage v.\n";
    for items in [
        "tt.f1 (total)",
        "tt.f1(total) tt.f2",
        "tt.f1 (total count maximum)",
        "tt.f1 (total by tt.f2)",
        "tt.f1 format \"zz9\" (total)",
        "tt.f1 label \"a\" (total)",
        "tt.f1 (total label \"a\" maximum)",
        "tt.f3[1] (total)",
        "(tt.f1 + 1) (total)",
        "v (total)",
        "v (total count)",
    ] {
        no_findings(&format!(
            "{head}for each tt break by tt.f2: display {items}. end.\n"
        ));
    }
    for statement in ["display v (tota).", "message v (total)."] {
        let found = findings(&format!("{head}for each tt: {statement} end.\n"));
        assert!(!found.is_empty(), "{statement}");
    }
}

/// The options of a variable that only its widget uses.
#[test]
fn a_variable_takes_the_options_of_its_widget() {
    let head = "define variable n as integer no-undo initial 2.\n";
    for options in [
        "font 2",
        "font n",
        "bgcolor 1 fgc 2",
        "dcolor 3 pfcol 4",
        "mouse-p \"a\"",
        "context-help-id 1",
        "drop-target",
        "not case-sensitive",
    ] {
        no_findings(&format!(
            "{head}define variable x as character no-undo {options}.\nmessage x n.\n"
        ));
    }
    for options in ["tooltip \"a\"", "dcol 1", "font"] {
        let found = findings(&format!(
            "{head}define variable x as character no-undo {options}.\nmessage x n.\n"
        ));
        assert!(!found.is_empty(), "{options}");
    }
}

/// `FIND` takes `USING` among its record options, and `OF` may follow them.
#[test]
fn find_takes_using_and_a_late_of() {
    let head = "define temp-table tt no-undo field a as integer field b as integer \
                index i is unique primary a b.\ndefine temp-table cc no-undo field a as integer.\n\
                prompt-for tt.a tt.b with frame f.\n";
    for statement in [
        "find tt using a and b.",
        "find tt using tt.a and tt.b no-lock no-error.",
        "find first tt using a no-error.",
        "find tt using frame f a and frame f b.",
        "find tt where tt.a = 1 using b.",
        "find tt using a use-index i.",
        "find tt no-lock using a.",
        "for each tt using a no-lock: end.",
        "find tt no-lock of cc no-error.",
        "find tt where tt.a = 1 of cc.",
    ] {
        no_findings(&format!("{head}{statement}\n"));
    }
    for statement in ["find tt using a, b.", "find tt using a and."] {
        let found = findings(&format!("{head}{statement}\n"));
        assert!(!found.is_empty(), "{statement}");
    }
}

/// With no schema the fields of a table are not known, so a bare name can be a
/// field wherever the compiler has a record of it: in the record phrase, in the
/// block of the phrase and in the body of its trigger.
#[test]
fn a_bare_name_beside_an_unread_record_is_no_finding() {
    for source in [
        "find first customer where customer.id = 1 and name = \"a\" no-lock no-error.",
        "for each customer where name = \"a\": message name. end.",
        "if can-find(first customer where name = \"a\") then.",
        "do for customer: message name. end.",
        "repeat for customer: message name. leave. end.",
        "define temp-table tt like customer. for each tt: message name. end.",
        "define temp-table tt like customer. define temp-table u like tt. for each u: message name. end.",
        "define buffer b for customer. for each b: message name. end.",
        "define temp-table tt field k as integer. for each tt, each customer: message name. end.",
        "for each customer: do: message name. end. end.",
        "for each customer: assign name = \"b\". message name[1] first-of(name). end.",
        "for each customer: name = \"b\". display name. end.",
        "on write of customer do:\n  message name.\nend.",
        "trigger procedure for write of customer.\nmessage name.",
        "define buffer b for customer. open query q for each b where name = \"a\".",
    ] {
        no_findings(&format!("{source}\n"));
    }
    for source in [
        "for each customer: end. message nosuch.",
        "find first customer where customer.id = 1. message nosuch.",
        "if can-find(first customer where name = \"a\") then. message nosuch.",
        "on write of customer do:\n  message name.\nend.\nmessage nosuch.",
        "define buffer b for customer. message nosuch.",
        "define temp-table tt field k as integer. for each tt: message nosuch. end.",
        "define temp-table tt field k as integer. find first tt where tt.k = nosuch.",
        "define temp-table tt field k as integer. if can-find(first tt where nosuch = 1) then.",
    ] {
        let found = findings(&format!("{source}\n"));
        assert!(
            found.iter().any(|f| f.contains("LINT0001")),
            "{source}\n{found:#?}"
        );
    }
}

/// After a `NEW GLOBAL SHARED` variable or parameter of the same name is
/// accepted and ignored: the name stays the global one.
#[test]
fn a_definition_after_a_global_shared_variable_is_ignored() {
    let global = "define new global shared variable x as character no-undo.\n";
    for later in [
        "define variable x as integer no-undo.\nx = \"a\".",
        "define input parameter x as integer no-undo.\nx = \"a\".",
        "define shared variable x as character no-undo.\nx = \"a\".",
        "define new global shared variable x as character no-undo.\nx = \"a\".",
        "var integer x.\nx = \"a\".",
        "define variable x as integer no-undo.\nprocedure p: x = \"a\". end.",
        "procedure p: define variable x as integer no-undo. x = 1. message x. end.",
    ] {
        no_findings(&format!("{global}{later}\nmessage x.\n"));
    }
    let found = findings(&format!(
        "{global}define variable x as integer no-undo.\nx = 1.\nmessage x.\n"
    ));
    assert!(found.iter().any(|f| f.contains("LINT0004")), "{found:#?}");

    for source in [
        "define variable x as integer no-undo.\n\
         define new global shared variable x as integer no-undo.",
        "define shared variable x as integer no-undo.\ndefine variable x as integer no-undo.",
        "define new shared variable x as integer no-undo.\ndefine variable x as integer no-undo.",
        "define new global shared temp-table x field a as integer.\n\
         define temp-table x field b as integer.",
    ] {
        let found = findings(&format!("{source}\n"));
        assert!(
            found.iter().any(|f| f.contains("SEM0001")),
            "{source}\n{found:#?}"
        );
    }
}

/// Spellings that OpenEdge takes and the documented keyword list does not give.
#[test]
fn a_keyword_has_the_abbreviations_the_compiler_takes() {
    no_findings(
        "block-lev on error undo, throw.\n\
         define temp-table tt no-undo field k as integer.\n\
         define buffer bt for tt.\n\
         define variable v as character no-undo.\n\
         define query q for tt.\n\
         form v bgc 1 fgcol 2 with frame f.\n\
         do transact: end.\n\
         do presel each tt: end.\n\
         open query q presel each tt.\n\
         run p1.\n\
         prompt v with frame f.\n\
         buffer-comp tt to bt save result in v no-error.\n\
         find first tt no-error.\n\
         message record-len(tt) get-collat(session:charset) web-con:type transaction.\n\
         proce p1:\n  message v.\nend proce.\n",
    );
}

#[test]
fn trans_and_the_abbreviations_in_a_dataset_are_keywords() {
    no_findings(
        "define temp-table a no-undo field k as integer.\n\
         define temp-table b no-undo field k as integer.\n\
         define dataset ds for a, b data-rel r for a, b relation-fields(k, k).\n\
         do trans: end.\n\
         message current-lang go-pend frame-val.\n",
    );
    for block in ["do tran: end.\n", "do transa: end.\n"] {
        let found = findings(block);
        assert!(
            found.iter().any(|f| f.contains("PARSE001")),
            "{block}{found:#?}"
        );
    }
}

/// Words of the documented keyword list that OpenEdge takes as names, and the
/// spellings between a keyword and its abbreviation.
#[test]
fn a_word_the_compiler_takes_as_a_name_is_a_name() {
    let names = [
        "table-number",
        "thread-safe",
        "no-focus",
        "no-attr-list",
        "skip-deleted-record",
        "value-changed",
        "disable-auto-zap",
        "del",
        "modul",
        "bgc",
        "proce",
        "prompt-",
    ];
    let mut source = String::new();
    for name in names {
        source.push_str(&format!(
            "define variable {name} as integer no-undo.\n{name} = 1.\nmessage {name}.\n"
        ));
    }
    no_findings(&source);
}

#[test]
fn a_lock_mode_of_two_words_is_reported() {
    let table = "define temp-table tt no-undo field k as integer.\n";
    for lock in ["exclusive lock", "share lock", "no lock"] {
        let found = findings(&format!("{table}find first tt {lock} no-error.\n"));
        assert!(
            found.iter().any(|f| f.contains("PARSE001")),
            "{lock}\n{found:#?}"
        );
    }
}

/// The lines where `check` of `file` reports a reserved word as a name.
fn refused_names(file: &str, source: &str) -> Vec<String> {
    findings_of(file, source)
        .into_iter()
        .filter_map(|finding| {
            let (line, rest) = finding.split_once(' ')?;
            let name = rest.strip_prefix("SEM0005 `")?.split('`').next()?;
            Some(format!("{line} {name}"))
        })
        .collect()
}

#[test]
fn a_reserved_word_is_no_name_of_a_definition() {
    let table = "define temp-table t field k as integer.\n";
    let query = format!("{table}define query q for t.\n");
    for (source, expected) in [
        (
            "define variable create as integer no-undo.\n".into(),
            "1 create",
        ),
        ("var integer Index.\n".into(), "1 Index"),
        (
            "define input parameter avail as integer no-undo.\n".into(),
            "1 avail",
        ),
        (
            "define temp-table first field k as integer.\n".into(),
            "1 first",
        ),
        (
            "define temp-table t field session as integer.\n".into(),
            "1 session",
        ),
        (
            format!("{table}define buffer transaction for t.\n"),
            "2 transaction",
        ),
        (
            format!("{table}procedure p:\n  define parameter buffer user for t.\nend procedure.\n"),
            "3 user",
        ),
        ("define stream today.\n".into(), "1 today"),
        ("define frame column with 1 column.\n".into(), "1 column"),
        ("define button param.\n".into(), "1 param"),
        ("define rectangle super size 1 by 1.\n".into(), "1 super"),
        (
            format!("{table}define dataset publish for t.\n"),
            "2 publish",
        ),
        (
            format!("{query}define data-source desc for query q.\n"),
            "3 desc",
        ),
        (
            "function trim returns integer ():\n  return 1.\nend function.\n".into(),
            "1 trim",
        ),
        (
            "function f returns integer (input col as integer):\n  return 1.\nend function.\n"
                .into(),
            "1 col",
        ),
    ] {
        let source: String = source;
        assert_eq!(refused_names("t.p", &source), [expected], "{source}");
    }
    for (member, expected) in [
        ("define public event create signature void ().", "2 create"),
        (
            "define private temp-table first field k as integer.",
            "2 first",
        ),
        (
            "method public void g(input avail as integer):\n  end method.",
            "2 avail",
        ),
        (
            "method public void g():\n    define variable index as integer no-undo.\n  end method.",
            "3 index",
        ),
    ] {
        let source = format!("class m:\n  {member}\nend class.\n");
        assert_eq!(refused_names("m.cls", &source), [expected], "{source}");
    }
}

#[test]
fn a_reserved_word_names_a_routine_and_a_class_member() {
    for source in [
        "procedure create:\nend procedure.\nrun create.\n",
        "function f returns integer (input character, logical) forward.\n\
         function f returns integer (input a as character, b as logical):\n\
         \x20 return 1.\n\
         end function.\n",
    ] {
        assert!(refused_names("t.p", source).is_empty(), "{source}");
    }
    for member in [
        "define private variable create as integer no-undo.",
        "define public property session as integer no-undo get. set.",
        "method public void delete():\n  end method.",
    ] {
        let source = format!("class m:\n  {member}\nend class.\n");
        assert!(refused_names("m.cls", &source).is_empty(), "{source}");
    }
}

#[test]
fn a_reserved_name_is_not_judged_where_the_text_is_not_certain() {
    for (file, source) in [
        // A preprocessor value writes the name, or a part of it is gone.
        (
            "t.p",
            "&scoped-define name create\ndefine variable {&name} as integer no-undo.\n",
        ),
        (
            "t.p",
            "define variable {&prefix}create as integer no-undo.\n",
        ),
        (
            "t.p",
            "&if opsys = \"x\" &then\ndefine variable create as integer no-undo.\n&endif\n",
        ),
        // An include that did not arrive can hold the `class` statement.
        (
            "t.p",
            "{missing.i}\ndefine variable create as integer no-undo.\n",
        ),
        // The includer of a fragment can be a class.
        (
            "t.i",
            "define private variable create as integer no-undo.\n",
        ),
    ] {
        assert!(refused_names(file, source).is_empty(), "{source}");
    }
}

/// With a schema loaded, the two values of `TRIGGER PROCEDURE FOR ASSIGN` are
/// definitions. The header requires them, so never reading one is no finding.
#[test]
fn an_assign_trigger_defines_its_values() {
    let project: &[(&str, &str)] = &[
        (
            "oxabl.toml",
            "[workspace]\nname = \"t\"\n[workspace.schema]\nfiles = [\"a.df\"]\n",
        ),
        (
            "a.df",
            "ADD TABLE \"tab\"\n  DUMP-NAME \"tab\"\n\nADD FIELD \"f1\" OF \"tab\" AS character\n  FORMAT \"x(8)\"\n",
        ),
    ];
    for source in [
        "trigger procedure for assign new value n as character.\nmessage n.\n",
        "trigger procedure for assign new n as character old o as character.\nmessage n.\n",
        "trigger procedure for assign new value n as character format \"x(8)\" label \"a\" initial \"c\"\n\
         \x20 old value o as character no-undo.\nmessage n o.\n",
        "trigger procedure for assign new n like tab.f1 old o like tab.f1.\n",
    ] {
        let found = findings_in(project, "t.p", source);
        assert!(found.is_empty(), "{source}\n{found:#?}");
    }

    let found = findings_in(
        project,
        "t.p",
        "trigger procedure for assign new n as character.\nmessage n m.\n",
    );
    assert_eq!(found, ["2 LINT0001 undefined symbol `m`"]);
}

/// `BUFFER t` names a record, so with no schema an unknown name there may be a
/// table, as in `FIND`.
#[test]
fn a_buffer_argument_needs_no_schema() {
    no_findings(
        "procedure p:\n\
         \x20 define parameter buffer b for customer.\n\
         end procedure.\n\
         function f returns logical (buffer b for customer):\n\
         \x20 return available b.\n\
         end function.\n\
         run p (buffer customer).\n\
         message f(buffer customer) buffer customer:name buffer db.customer:name.\n",
    );
    assert_eq!(
        findings(
            "function f returns logical (input c as character):\n\
             \x20 return c = \"\".\n\
             end function.\n\
             message f(customer).\n"
        ),
        ["4 LINT0001 undefined symbol `customer`"]
    );
}

/// The colors and the font of a `DISPLAY` item are options that read their
/// expression, also after `VIEW-AS`.
#[test]
fn a_display_item_takes_colors_and_a_font() {
    for options in [
        "bgcolor n",
        "fgc n + 1",
        "dcolor n",
        "pfcolor n",
        "font n",
        "view-as text fgcolor n format \"x(3)\"",
        "view-as fill-in size 10 by 1 bgcolor n font 2",
        "@ v fgcolor n",
        "fgcolor (n) bgcolor -1",
    ] {
        no_findings(&format!(
            "define variable v as character no-undo.\n\
             define variable n as integer no-undo.\n\
             n = 1.\n\
             display v {options} with frame f.\n"
        ));
    }
}

/// An option word that no operand follows is the name of an item.
#[test]
fn a_display_item_may_be_named_like_a_color_option() {
    no_findings(
        "define variable v as character no-undo.\n\
         define variable fgc as integer no-undo.\n\
         define variable bgcolor as integer no-undo.\n\
         assign fgc = 1 bgcolor = 2.\n\
         display v fgc format \"9\" bgcolor with frame f.\n",
    );
}

/// A reference whose text expands to nothing, as `{{&empty}}`, reads as
/// nothing. An empty name names no file, so no include directory is read.
#[test]
fn an_include_reference_that_expands_to_nothing_reads_nothing() {
    let tmp = TempDir::new().unwrap();
    fs::write(
        tmp.path().join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
    )
    .unwrap();
    let preproc = |source: &str| -> Vec<String> {
        fs::write(tmp.path().join("t.p"), source).unwrap();
        let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .current_dir(tmp.path())
            .args(["check", "--json", "--no-format", "t.p"])
            .output()
            .unwrap();
        let report: Value = serde_json::from_slice(&out.stdout).unwrap();
        assert_eq!(report["diagnostics"], serde_json::json!([]), "{report}");
        report["preproc"]
            .as_array()
            .into_iter()
            .flatten()
            .map(|d| d["code"].as_str().unwrap().to_owned())
            .collect()
    };
    assert_eq!(
        preproc(
            "&global-define empty\n\
             define variable x{{&empty}}y as integer no-undo.\n\
             message {{&empty}} {{&undefined}}.\n\
             xy = 1.\n\
             message xy.\n"
        ),
        Vec::<String>::new()
    );
    assert_eq!(
        preproc("&global-define empty\nmessage 1 { {&empty} }.\n"),
        ["PREPROC007"]
    );
}

/// The constants and handles that take no argument list are operands.
#[test]
fn a_constant_keyword_is_a_value() {
    for value in [
        "READ-AVAILABLE",
        "READ-EXACT-NUM",
        "FIND-NEXT-OCCURRENCE + FIND-WRAP-AROUND",
        "SEARCH-TARGET",
        "PROCEDURE-CALL-TYPE",
        "SAX-RUNNING",
    ] {
        no_findings(&format!(
            "define variable iMode as integer no-undo.\niMode = {value}.\nmessage iMode.\n"
        ));
    }
}

/// A statement keyword with an argument list is a call only in a file that
/// declares a method of that name.
#[test]
fn a_method_named_like_a_statement_is_called_without_a_receiver() {
    let class = |method: &str| {
        format!(
            "class Shape:\n\
             \x20 constructor public Shape():\n\
             \x20   Release(1, \"b\").\n\
             \x20 end constructor.\n\
             \x20 method public void {method}(input iCount as integer, input cText as character):\n\
             \x20   message iCount cText.\n\
             \x20 end method.\n\
             end class.\n"
        )
    };
    let called = findings_of("Shape.cls", &class("Release"));
    assert!(called.is_empty(), "{called:#?}");
    let statement = findings_of("Shape.cls", &class("Discard"));
    assert!(
        statement.iter().any(|f| f.starts_with("3 PARSE001 ")),
        "{statement:#?}"
    );
}

/// `END METHOD` declares nothing. A fragment of a class body starts with the
/// word `method`.
#[test]
fn the_end_of_a_method_declares_no_name() {
    let found = findings_of(
        "Shape.cls",
        "class Shape:\n\
         \x20 method public void Draw():\n\
         \x20 end method.\n\
         end class.\n\
         Release(1, \"b\").\n",
    );
    assert!(
        found.iter().any(|f| f.starts_with("5 PARSE001 ")),
        "{found:#?}"
    );
    let found = findings_of(
        "body.i",
        "method public void Release(input iCount as integer, input cText as character):\n\
         \x20 message iCount cText.\n\
         end method.\n\
         method public void Draw():\n\
         \x20 Release(1, \"b\").\n\
         end method.\n",
    );
    assert!(found.is_empty(), "{found:#?}");
}

const TABLE: &[(&str, &str)] = &[
    (
        "oxabl.toml",
        "[workspace]\nname = \"t\"\n[workspace.schema]\nfiles = [\"a.df\"]\n[workspace.lint]\nenable = [\"strict\"]\n",
    ),
    (
        "a.df",
        "ADD TABLE \"tab\"\n  DUMP-NAME \"tab\"\n\nADD FIELD \"f1\" OF \"tab\" AS character\n  FORMAT \"x(8)\"\n",
    ),
];

/// The error that a statement throws is read: a field that is not there and a
/// value that is `?`.
#[test]
fn the_operand_of_throw_is_read() {
    let found = findings_in(
        TABLE,
        "t.p",
        "undo, throw new Progress.Lang.AppError(tab.f2, 1).\n",
    );
    assert!(
        found.iter().any(|f| f.starts_with("1 LINT0003 ")),
        "{found:#?}"
    );
}

/// An item of `DISPLAY` and an option of its phrase use a value that can be `?`.
#[test]
fn a_display_uses_the_values_of_its_items() {
    let found = findings_in(
        TABLE,
        "t.p",
        "define variable dtDue as date no-undo.\n\
         display dtDue + 1.\n",
    );
    assert!(found.iter().any(|f| f.starts_with("2 NL")), "{found:#?}");
}

/// A `RUN` that reads a variable of a block is a read whose path is known.
#[test]
fn run_reads_the_variable_of_a_block() {
    let source = |guard: &str| {
        format!(
            "define input parameter lValid as logical no-undo.\n\
             if not lValid then do:\n\
             \x20 {guard}\n\
             end.\n\
             else do:\n\
             \x20 define variable cName as character no-undo.\n\
             \x20 cName = \"a\".\n\
             end.\n\
             run show (input cName).\n\
             procedure show:\n\
             \x20 define input parameter ipName as character no-undo.\n\
             \x20 message ipName.\n\
             end procedure.\n"
        )
    };
    no_findings(&source("return."));
    let found = findings(&source("message 1."));
    assert!(found.iter().any(|f| f.contains(" LINT0005 ")), "{found:#?}");
}

/// Text that is gone from one definition leaves the later ones certain.
#[test]
fn a_reserved_name_after_text_that_is_gone_is_judged() {
    let source = "define variable {&prefix}iCount as integer no-undo.\n\
                  define variable create as integer no-undo.\n";
    assert_eq!(refused_names("t.p", source), ["2 create"]);
}

/// A temp-table that a parameter names has its definition elsewhere, and a
/// table word there is judged once.
#[test]
fn a_table_parameter_defines_no_name() {
    let source = "define temp-table first field k as integer.\n\
                  procedure p:\n\
                  \x20 define input parameter table for first.\n\
                  end procedure.\n";
    assert_eq!(refused_names("t.p", source), ["1 first"]);
}
