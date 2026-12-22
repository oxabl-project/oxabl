//! The programs of the compiler runs about names, aliases and names built at
//! run time, as the design records them. The parent file holds MN15, MN17 and
//! the rest of MN18. A source line is one statement of the program.

use super::programs::{analyzed, both_orders, compiled, connected, field};
use super::*;

/// What each record name of `source` means, without its key. A name that the
/// analysis records twice is one entry.
fn meant(schema: &Schema, source: &str) -> Vec<String> {
    let semantic = analyzed(source, schema);
    let mut meant: Vec<String> = records(source, &semantic, schema)
        .iter()
        .map(|record| record.split(" | ").next().unwrap().to_owned())
        .collect();
    meant.dedup();
    meant
}

#[track_caller]
fn each(schema: &Schema, programs: &[(&str, &str, &[&str])]) {
    let mut wrong = Vec::new();
    for (step, source, expected) in programs {
        let found = meant(schema, source);
        if found != *expected {
            wrong.push(format!("{step}: {found:?}, not {expected:?}: {source:?}"));
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

#[track_caller]
fn each_field(schema: &Schema, programs: &[(&str, &str, &str, &str)]) {
    let mut wrong = Vec::new();
    for (step, source, name, expected) in programs {
        let found = field(schema, source, name);
        if found != *expected {
            wrong.push(format!(
                "{step}: {name} {found}, not {expected}: {source:?}"
            ));
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

#[test]
fn mn01_to_mn10_a_record_name_and_its_qualifier() {
    let ambiguous = [
        "acct: ambiguous dba.acct,dbb.acct",
        "acct: ambiguous dbb.acct,dba.acct",
    ];
    for (schema, expected) in both_orders().iter().zip(ambiguous) {
        each(schema, &[("MN01", "FIND FIRST acct.", &[expected])]);
    }
    let schema = compiled();
    let dbb = ["dbb.acct: one dbb.acct"];
    each(
        &schema,
        &[
            ("MN02", "FIND FIRST dbb.acct.\nDISPLAY dbb.acct.k.", &dbb),
            (
                "MN03",
                "DEFINE BUFFER b FOR dbb.acct.\nFIND FIRST b.\nDISPLAY k.",
                &dbb,
            ),
            (
                "MN04",
                "FIND FIRST dbc.acct.",
                &["dbc.acct: not-known UnknownQualifier [dba.acct,dbb.acct]"],
            ),
            (
                "MN05 onl",
                "FIND FIRST onl.",
                &["onl: ambiguous dba.onlya,dbb.onlyb"],
            ),
            (
                "MN05 inv",
                "FIND FIRST inv.",
                &["inv: ambiguous dba.invoice,dbb.invline"],
            ),
            (
                "MN06",
                "FIND FIRST invo.\nFIND FIRST onlyb.\nFIND FIRST dbb.onl.",
                &[
                    "invo: one dba.invoice",
                    "onlyb: one dbb.onlyb",
                    "dbb.onl: one dbb.onlyb",
                ],
            ),
            (
                "MN08",
                "DEFINE TEMP-TABLE tt LIKE acct.",
                &["acct: ambiguous dba.acct,dbb.acct"],
            ),
            ("MN08 dbb", "DEFINE TEMP-TABLE tt LIKE dbb.acct.", &dbb),
            (
                "MN09",
                "DEFINE VARIABLE v LIKE acct.k.",
                &["acct: ambiguous dba.acct,dbb.acct"],
            ),
            ("MN09 dbb", "DEFINE VARIABLE v LIKE dbb.acct.kb.", &dbb),
            (
                "MN10 buffer",
                "DEFINE BUFFER b FOR acct.",
                &["acct: ambiguous dba.acct,dbb.acct"],
            ),
            (
                "MN10 CAN-FIND",
                "DISPLAY CAN-FIND(FIRST acct).",
                &["acct: ambiguous dba.acct,dbb.acct"],
            ),
        ],
    );
    // The table of a query is in the side table of operands.
    let query = analyzed("DEFINE QUERY q FOR acct.", &schema);
    let found: Vec<_> = query.operand_resolutions().values().collect();
    assert!(
        matches!(found.as_slice(), [(TableResolution::Ambiguous { .. }, _)]),
        "MN10 query: {found:?}"
    );
    for schema in both_orders() {
        each(
            &schema,
            &[("MN07", "FIND FIRST item.", &["item: one dba.item"])],
        );
    }
    each_field(
        &schema,
        &[
            (
                "MN02",
                "FIND FIRST dbb.acct.\nDISPLAY dbb.acct.k.",
                "k",
                "resolved",
            ),
            (
                "MN03",
                "DEFINE BUFFER b FOR dbb.acct.\nFIND FIRST b.\nDISPLAY k.",
                "k",
                "resolved",
            ),
            (
                "MN08",
                "DEFINE TEMP-TABLE tt LIKE dbb.acct.\nFOR EACH tt:\nDISPLAY kb.\nEND.",
                "kb",
                "resolved",
            ),
        ],
    );
}

#[test]
fn mn11_to_mn14_local_names_and_qualified_names() {
    let schema = compiled();
    let temp_table = "DEFINE TEMP-TABLE acct FIELD z AS INTEGER.\nFIND FIRST acct.\n\
                      DISPLAY acct.z.";
    let beside = "DEFINE TEMP-TABLE acct FIELD z AS INTEGER.\nFIND FIRST dba.acct.\n\
                  DISPLAY dba.acct.ka.";
    let buffer = "DEFINE BUFFER acct FOR dbb.acct.\nFIND FIRST acct.\nDISPLAY acct.kb.";
    each(
        &schema,
        &[
            ("MN11 temp-table", temp_table, &[]),
            ("MN11 qualified", beside, &["dba.acct: one dba.acct"]),
            ("MN11 buffer", buffer, &["dbb.acct: one dbb.acct"]),
            (
                "MN12",
                "FOR EACH dba.acct NO-LOCK, EACH dbb.acct NO-LOCK:\nEND.",
                &["dba.acct: one dba.acct", "dbb.acct: one dbb.acct"],
            ),
            ("MN14", "FIND FIRST dba.onlyb.", &[]),
        ],
    );
    each_field(
        &schema,
        &[
            ("MN11 qualified", beside, "ka", "resolved"),
            ("MN11 buffer", buffer, "kb", "resolved"),
            ("MN13 kb", "DISPLAY dbb.acct.kb.", "kb", "resolved"),
            ("MN13 not in dba", "DISPLAY dba.acct.kb.", "kb", "unknown"),
        ],
    );
}

#[test]
fn mn18_a_field_and_an_unknown_name_of_the_table() {
    let dbb_table: &[(&str, &[&str])] = &[("dbb", &["acct", "fa", "invl", "onlyb"])];
    let dba: String = dbb_table.iter().map(|(n, f)| table(n, f)).collect();
    let dbb = table("invline", &["i"]) + &table("onlyb", &["y"]);
    let schema = load_texts(&[("dba", Some(dba)), ("dbb", Some(dbb))], &[]);
    let after_find = |statement: &str| format!("FIND FIRST dbb NO-ERROR.\n{statement}");
    for (statement, name, expected) in [
        ("DISPLAY dbb.f.", "f", "resolved"),
        ("DISPLAY dbb.zz.", "zz", "unknown"),
        ("ASSIGN dbb.fa = 1.", "fa", "resolved"),
    ] {
        each_field(&schema, &[("MN18", &after_find(statement), name, expected)]);
    }
    each(
        &schema,
        &[(
            "MN18 LIKE",
            &after_find("DEFINE VARIABLE v LIKE dbb.fa."),
            &["dbb: one dba.dbb"],
        )],
    );
}

#[test]
fn mn19_to_mn22_abbreviations_and_two_buffers() {
    let schema = compiled();
    for schema in both_orders() {
        each(&schema, &[("MN19", "FIND FIRST _fil NO-ERROR.", &[])]);
    }
    let after_alias = connected(&["dba", "dbb"], &[], &[("dictdb", "dbb")]);
    each(&after_alias, &[("MN19", "FIND FIRST _fil NO-ERROR.", &[])]);
    let both = ["dba.acct: one dba.acct", "dbb.acct: one dbb.acct"];
    // A bare field of the second record of a join is not modelled, with one
    // database too, so MN20 asserts only the field of the first record.
    let first = "FOR EACH dba.acct NO-LOCK, EACH dbb.acct NO-LOCK:\nDISPLAY ka.\nEND.";
    let onlyb = "FOR EACH dba.acct NO-LOCK, EACH dbb.onlyb NO-LOCK:\nDISPLAY y k.\nEND.";
    each(
        &schema,
        &[
            ("MN20", first, &both),
            (
                "MN20 onlyb",
                onlyb,
                &["dba.acct: one dba.acct", "dbb.onlyb: one dbb.onlyb"],
            ),
            (
                "MN21 before",
                "FIND FIRST dbb.inv.",
                &["dbb.inv: one dbb.invline"],
            ),
            (
                "MN21 before",
                "FIND FIRST acc.",
                &["acc: ambiguous dba.acct,dbb.acct"],
            ),
        ],
    );
    each_field(
        &schema,
        &[
            ("MN20", first, "ka", "resolved"),
            ("MN20 onlyb", onlyb, "k", "resolved"),
        ],
    );
    let added = connected(&["dba", "dbb"], &[("dbb", "acc"), ("dbb", "invz")], &[]);
    let through = "FIND FIRST dba.acc.\nDISPLAY dba.acc.ka.";
    each(
        &added,
        &[
            ("MN21", through, &["dba.acc: one dba.acct"]),
            ("MN21", "FIND FIRST dbb.inv.", &[]),
            (
                "MN21",
                "FIND FIRST dbb.invl.",
                &["dbb.invl: one dbb.invline"],
            ),
            (
                "MN21",
                "FIND FIRST acc.\nDISPLAY acc.z.",
                &["acc: one dbb.acc"],
            ),
        ],
    );
    each_field(
        &added,
        &[
            ("MN21", through, "ka", "resolved"),
            (
                "MN21",
                "FIND FIRST dba.acc.\nDISPLAY dba.acc.z.",
                "z",
                "unknown",
            ),
        ],
    );
    let zz = connected(&["dba", "dbb"], &[("dbb", "_zz")], &[]);
    each(&zz, &[("MN22", "FIND FIRST _zz.", &["_zz: one dbb._zz"])]);
}

#[test]
fn mn23_and_mn25_an_abbreviation_is_decided_database_by_database() {
    let pair = [("dba", "wza"), ("dba", "wzb")];
    let three = [
        ("dba", "wza"),
        ("dba", "wzb"),
        ("dbb", "wzc"),
        ("dbb", "invz"),
    ];
    for order in [["dba", "dbb"], ["dbb", "dba"]] {
        each(
            &connected(&order, &pair, &[]),
            &[("MN23 without wzc", "FIND FIRST wz.", &[])],
        );
        each(
            &connected(&order, &three, &[]),
            &[
                ("MN23", "FIND FIRST wz.", &["wz: one dbb.wzc"]),
                ("MN23", "FIND FIRST dba.wz.", &[]),
                ("MN23", "FIND FIRST dbb.wz.", &["dbb.wz: one dbb.wzc"]),
                ("MN23", "FIND FIRST inv.", &["inv: one dba.invoice"]),
            ],
        );
    }
    let dropped = [("dba", "wza"), ("dbb", "wzc")];
    let ambiguous = [
        "wz: ambiguous dba.wza,dbb.wzc",
        "wz: ambiguous dbb.wzc,dba.wza",
    ];
    for (order, expected) in [["dba", "dbb"], ["dbb", "dba"]].iter().zip(ambiguous) {
        each(
            &connected(order, &dropped, &[]),
            &[("MN25", "FIND FIRST wz.", &[expected])],
        );
    }
}

#[test]
fn mn24_the_catalog_is_in_every_database() {
    let added = [("dbb", "_fix"), ("dbb", "_qxy")];
    for order in [["dba", "dbb"], ["dbb", "dba"]] {
        let schema = connected(&order, &added, &[]);
        let sequence = format!("_sequen: one {}._Sequence", order[0]);
        let trigger = format!("_file-t: one {}._File-Trig", order[0]);
        each(
            &schema,
            &[
                ("MN24", "FIND FIRST _sequen.", &[sequence.as_str()]),
                ("MN24", "FIND FIRST _file-t.", &[trigger.as_str()]),
                (
                    "MN24",
                    "FIND FIRST dbb._sequen.",
                    &["dbb._sequen: one dbb._Sequence"],
                ),
                (
                    "MN24",
                    "FIND FIRST dba._file-t.",
                    &["dba._file-t: one dba._File-Trig"],
                ),
                ("MN24", "FIND FIRST dbb._fil.", &[]),
                ("MN24", "FIND FIRST dba._fil.", &[]),
                ("MN24", "FIND FIRST dbb._fi.", &[]),
                ("MN24", "FIND FIRST dba._fi.", &[]),
                ("MN24", "FIND FIRST _fi.", &[]),
                ("MN24", "FIND FIRST _fix.", &["_fix: one dbb._fix"]),
                ("MN24", "FIND FIRST _qx.", &["_qx: one dbb._qxy"]),
                ("MN24", "FIND FIRST dbb._qx.", &["dbb._qx: one dbb._qxy"]),
            ],
        );
    }
}

#[test]
fn mn26_and_mn27_a_third_database_takes_a_name() {
    let added = [("dba", "wza"), ("dba", "wzb"), ("dbb", "wzc")];
    let x = "FIND FIRST wz NO-ERROR.\nMESSAGE wz.x.";
    let w = "FIND FIRST wz NO-ERROR.\nMESSAGE wz.w.";
    for (order, acct) in [
        (
            ["dba", "dbb", "dbc"],
            "acct: ambiguous dba.acct,dbb.acct,dbc.acct",
        ),
        (
            ["dbc", "dbb", "dba"],
            "acct: ambiguous dbc.acct,dbb.acct,dba.acct",
        ),
    ] {
        let schema = connected(&order, &added, &[]);
        each(
            &schema,
            &[
                ("MN26", "FIND FIRST onl.", &["onl: one dbc.onl"]),
                ("MN26", "FIND FIRST wz.", &["wz: one dbc.wz"]),
                ("MN26", "FIND FIRST acct.", &[acct]),
            ],
        );
        each_field(
            &schema,
            &[("MN27", x, "x", "resolved"), ("MN27", w, "w", "unknown")],
        );
    }
    let schema = connected(&["dba", "dbb"], &added, &[]);
    each(
        &schema,
        &[
            (
                "MN26",
                "FIND FIRST onl.",
                &["onl: ambiguous dba.onlya,dbb.onlyb"],
            ),
            ("MN26", "FIND FIRST wz.", &["wz: one dbb.wzc"]),
            (
                "MN26",
                "FIND FIRST acct.",
                &["acct: ambiguous dba.acct,dbb.acct"],
            ),
        ],
    );
    each_field(
        &schema,
        &[("MN27", x, "x", "unknown"), ("MN27", w, "w", "resolved")],
    );
}

#[test]
fn ma01_to_ma03_an_alias_and_dictdb() {
    let program = "FIND FIRST dictdb.acct.\nDISPLAY dictdb.acct.ka.";
    let [dba_first, dbb_first] = both_orders();
    let through_dba: &[&str] = &["dictdb.acct: one dba.acct"];
    let through_dbb: &[&str] = &["dictdb.acct: one dbb.acct"];
    each(&dba_first, &[("MA01", program, through_dba)]);
    each_field(&dba_first, &[("MA01", program, "ka", "resolved")]);
    each(&dbb_first, &[("MA01", program, through_dbb)]);
    each_field(&dbb_first, &[("MA01", program, "ka", "unknown")]);
    each(
        &dba_first,
        &[(
            "MA02 without",
            "FIND FIRST xx.acct.",
            &["xx.acct: not-known UnknownQualifier [dba.acct,dbb.acct]"],
        )],
    );
    let xx = connected(&["dba", "dbb"], &[], &[("xx", "dbb")]);
    each(
        &xx,
        &[("MA02", "FIND FIRST xx.acct.", &["xx.acct: one dbb.acct"])],
    );
    let dictdb = connected(&["dba", "dbb"], &[], &[("dictdb", "dbb")]);
    each(&dictdb, &[("MA03", program, through_dbb)]);
    each_field(&dictdb, &[("MA03", program, "ka", "unknown")]);
}

/// A handle, and a `CREATE BUFFER` of each literal.
fn create_buffer(literal: &str) -> String {
    format!("DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE BUFFER h FOR TABLE \"{literal}\".")
}

#[test]
fn md01_to_md03_a_name_built_at_run_time() {
    for order in [["dba", "dbb"], ["dbb", "dba"]] {
        let schema = connected(&order, &[], &[]);
        let first = format!("\"acct\": one {}.acct", order[0]);
        each(
            &schema,
            &[
                ("MD01", &create_buffer("acct"), &[first.as_str()]),
                (
                    "MD01",
                    &create_buffer("dba.acct"),
                    &["\"dba.acct\": one dba.acct"],
                ),
                (
                    "MD01",
                    &create_buffer("dbb.acct"),
                    &["\"dbb.acct\": one dbb.acct"],
                ),
                ("MD01", &create_buffer("acc"), &[]),
                (
                    "MD03",
                    &create_buffer("onlyb"),
                    &["\"onlyb\": one dbb.onlyb"],
                ),
                (
                    "MD03",
                    &create_buffer("invline"),
                    &["\"invline\": one dbb.invline"],
                ),
            ],
        );
        // A prepared query names the buffers it was given, so its text names
        // no table.
        let query = format!(
            "{}\nDEFINE VARIABLE hq AS HANDLE NO-UNDO.\nCREATE QUERY hq.\n\
             hq:SET-BUFFERS(h).\nhq:QUERY-PREPARE(\"FOR EACH acct\").\n\
             hq:QUERY-PREPARE(\"FOR EACH dbb.acct\").",
            create_buffer("dba.acct")
        );
        each(
            &schema,
            &[("MD02", &query, &["\"dba.acct\": one dba.acct"])],
        );
    }
}

#[test]
fn md05_the_catalog_of_a_name_built_at_run_time() {
    let program = format!("{}\nFIND FIRST _file.", create_buffer("_file"));
    for order in [["dba", "dbb"], ["dbb", "dba"]] {
        let run_time = format!("\"_file\": one {}._File", order[0]);
        let schema = connected(&order, &[], &[("dictdb", "dbb")]);
        each(
            &schema,
            &[(
                "MD05",
                &program,
                &[run_time.as_str(), "_file: one dbb._File"],
            )],
        );
    }
}

#[test]
fn ms01_to_ms06_a_sequence_of_two_databases() {
    let schema = load(&[DBA, DBB], &[]);
    let ambiguous = "seqab: ambiguous dba.seqab,dbb.seqab | any seqab";
    let in_dbb = "seqab: one dbb.seqab | in(dbb) seqab";
    check(
        &schema,
        "DISPLAY NEXT-VALUE(seqab).",
        &[ambiguous],
        &["external"],
    );
    check(
        &schema,
        "DISPLAY NEXT-VALUE(seqab, dbb).\nDISPLAY NEXT-VALUE(seqab).",
        &[in_dbb, ambiguous],
        &["resolved", "external"],
    );
    check(
        &schema,
        "DISPLAY NEXT-VALUE(seqab, dbb) NEXT-VALUE(seqa) NEXT-VALUE(seqb).",
        &[
            in_dbb,
            "seqa: one dba.seqa | any seqa",
            "seqb: one dbb.seqb | any seqb",
        ],
        &["resolved", "resolved", "resolved"],
    );
    check(&schema, "DISPLAY NEXT-VALUE(seqa, dbb).", &[], &["unknown"]);
    check(
        &schema,
        "DISPLAY CURRENT-VALUE(seqab, dictdb).",
        &["seqab: one dba.seqab | in(dba) seqab via dictdb"],
        &["resolved"],
    );
    for source in [
        "DISPLAY NEXT-VALUE(dbb.seqab).",
        "DISPLAY NEXT-VALUE(dba.seqb).",
        "DISPLAY NEXT-VALUE(dba.seqa).",
        "DISPLAY CURRENT-VALUE(dictdb.seqab).",
        "DISPLAY NEXT-VALUE(dbc.seqab).",
    ] {
        check(&schema, source, &[], &["external"]);
    }
    let long = load(&[("dba", Some(&["seqab", "seqa", "seqlong"])), DBB], &[]);
    for source in [
        "DISPLAY NEXT-VALUE(seqlo).",
        "DISPLAY NEXT-VALUE(seqlo, dba).",
        "DISPLAY NEXT-VALUE(seqzz).",
    ] {
        check(&long, source, &[], &["unknown"]);
    }
    check(
        &long,
        "DISPLAY NEXT-VALUE(seqlong).",
        &["seqlong: one dba.seqlong | any seqlong"],
        &["resolved"],
    );
}

#[test]
fn md04_a_dynamic_sequence_function_names_its_database() {
    for order in [[DBA, DBB], [DBB, DBA]] {
        let schema = load(&order, &[]);
        let first = order[0].0;
        let dictdb = format!("\"seqab\": one {first}.seqab | in({first}) seqab via dictdb");
        for (database, sequence, expected) in [
            ("dba", "seqab", "\"seqab\": one dba.seqab | in(dba) seqab"),
            ("dbb", "seqab", "\"seqab\": one dbb.seqab | in(dbb) seqab"),
            ("dbb", "seqb", "\"seqb\": one dbb.seqb | in(dbb) seqb"),
            ("dictdb", "seqab", dictdb.as_str()),
        ] {
            let source = format!("MESSAGE DYNAMIC-CURRENT-VALUE(\"{sequence}\", \"{database}\").");
            check(&schema, &source, &[expected], &["resolved"]);
        }
        check(
            &schema,
            "MESSAGE DYNAMIC-CURRENT-VALUE(\"seqb\", \"dba\").",
            &[],
            &["unknown"],
        );
    }
}

#[test]
fn mn29_a_bare_name_of_two_tables_is_the_field_of_a_record_in_scope() {
    let dba =
        table("item", &["i"]) + &table("orderline", &["n", "item"]) + &table("shipline", &["item"]);
    let dbb = table("item", &["j"]);
    let schema = load_texts(&[("dba", Some(dba)), ("dbb", Some(dbb))], &[]);
    let line: &[&str] = &["orderline: one dba.orderline"];
    let found = "FIND FIRST orderline NO-ERROR.\n";
    for statement in [
        "DISPLAY item.",
        "ASSIGN item = 1.",
        "item = 2.",
        "EXPORT item.",
        "DO WITH FRAME f: UPDATE item. END.",
        "FIND FIRST orderline WHERE orderline.n = item NO-ERROR.",
    ] {
        let source = format!("{found}{statement}");
        each(&schema, &[("MN29", &source, line)]);
        each_field(&schema, &[("MN29", &source, "item", "resolved")]);
    }
    // Statements that only the text of their operands reads.
    let choose = format!("{found}CHOOSE FIELD item.");
    let by = "FOR EACH orderline BREAK BY item: IF FIRST-OF(item) THEN . END.";
    each(
        &schema,
        &[("MN29 choose", &choose, line), ("MN29 by", by, line)],
    );
    for source in [choose.as_str(), by] {
        let semantic = analyzed(source, &schema);
        let ambiguous = semantic
            .operand_resolutions()
            .values()
            .filter(|(found, _)| matches!(found, TableResolution::Ambiguous { .. }));
        assert_eq!(ambiguous.count(), 0, "{source}");
    }
    // Two records with the field: the compiler refuses the field (72), so no
    // rule reports the two tables.
    let two = format!("{found}FIND FIRST shipline NO-ERROR.\nDISPLAY item.");
    let both: &[&str] = &[line[0], "shipline: one dba.shipline"];
    each(&schema, &[("MN29 two records", &two, both)]);
    // With no record that has the field, and in a record position, the name is
    // the two tables.
    let ambiguous: &[&str] = &["item: ambiguous dba.item,dbb.item"];
    each(&schema, &[("MN29 no record", "DISPLAY item.", ambiguous)]);
    for statement in [
        "MESSAGE AVAILABLE item.",
        "MESSAGE CAN-FIND(FIRST item).",
        "MESSAGE BUFFER item:NAME.",
        "DISPLAY ROWID(item).",
    ] {
        let source = format!("{found}{statement}");
        each(
            &schema,
            &[("MN29 record position", &source, &[line[0], ambiguous[0]])],
        );
    }
}
