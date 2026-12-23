use super::*;

const EDGE_KINDS: [EdgeKind; 8] = [
    EdgeKind::DirectInclude,
    EdgeKind::TransitiveInclude,
    EdgeKind::SchemaTable,
    EdgeKind::ClassReference,
    EdgeKind::ProgramReference,
    EdgeKind::SharedProducer,
    EdgeKind::SchemaSequence,
    EdgeKind::SchemaLookup,
];

const DEGRADED: [DegradedReason; 6] = [
    DegradedReason::ParseRecovered,
    DegradedReason::UnresolvedInclude,
    DegradedReason::UnreadableInclude,
    DegradedReason::PreprocessorLoss,
    DegradedReason::UnmodelledStatement,
    DegradedReason::TooManyOperands,
];

const REASONS: [UnresolvedReason; 6] = [
    UnresolvedReason::NotInScope,
    UnresolvedReason::External,
    UnresolvedReason::NoSchema,
    UnresolvedReason::AbsentFromWorkspace,
    UnresolvedReason::PresentButUnusable,
    UnresolvedReason::Unknowable,
];

const SYMBOL_KINDS: [SymbolKind; 7] = [
    SymbolKind::File,
    SymbolKind::Class,
    SymbolKind::Interface,
    SymbolKind::Procedure,
    SymbolKind::Function,
    SymbolKind::Table,
    SymbolKind::SharedVariable,
];

fn set(names: &[&str]) -> BTreeSet<String> {
    names.iter().map(|name| (*name).to_owned()).collect()
}

/// Every kind of subject of a symbol row, and each form of its file.
fn symbols(own: &str) -> Vec<Arc<SymbolRow>> {
    let subjects = [
        SymbolSubject::File {
            path: own.to_owned(),
        },
        SymbolSubject::File {
            path: "/w/other.p".to_owned(),
        },
        SymbolSubject::Table {
            name: "item".to_owned(),
            database: None,
        },
        SymbolSubject::Table {
            name: "item".to_owned(),
            database: Some("stock".to_owned()),
        },
        SymbolSubject::Sequence {
            name: "next-item".to_owned(),
            database: None,
        },
        SymbolSubject::Sequence {
            name: "next-item".to_owned(),
            database: Some("stock".to_owned()),
        },
    ];
    let files = [None, Some(own.to_owned()), Some("/w/other.p".to_owned())];
    SYMBOL_KINDS
        .into_iter()
        .enumerate()
        .map(|(at, kind)| {
            Arc::new(SymbolRow {
                id: format!("row:{at}"),
                name: format!("Näme{at}"),
                kind,
                file: files[at % files.len()].clone(),
                span: at
                    .is_multiple_of(2)
                    .then_some(ByteSpan { start: 3, end: 9 }),
                subject: subjects[at % subjects.len()].clone(),
            })
        })
        .collect()
}

fn dynamic() -> DynamicCalls {
    DynamicCalls {
        run_value: true,
        dynamic_new: false,
        dynamic_invoke: true,
        dynamic_property: false,
        reflection: true,
        member_reflection: false,
        subscribed: set(&["onsave", "onload"]),
        subscribed_computed: true,
        dynamic_function: false,
        dynamic_function_computed: true,
        unfollowed: set(&["refresh"]),
        unfollowed_any: false,
        plain_runs: [
            ("calc".to_owned(), String::new()),
            ("post".to_owned(), "lib.p".to_owned()),
        ]
        .into(),
        rcode_runs: set(&["legacy"]),
        adds_super_procedure: true,
        event_names: set(&["changed"]),
        event_computed: false,
        name_strings: set(&["a", "b,c"]),
    }
}

/// A part with each kind of row, reference and reason.
fn part(file: &str) -> FilePart {
    let subjects = [
        Arc::new(Subject::file("/w/shared.i")),
        Arc::new(Subject::Table("item".to_owned())),
        Arc::new(Subject::Sequence("next-item".to_owned())),
        Arc::new(Subject::Lookup("stock.item".to_owned())),
    ];
    let span = |at: usize| {
        at.is_multiple_of(2).then(|| Span {
            start: 1,
            end: 1 + u32::try_from(at).expect("a small number"),
        })
    };
    let rows = EDGE_KINDS
        .into_iter()
        .enumerate()
        .map(|(at, kind)| (Arc::clone(&subjects[at % 4]), kind, span(at)))
        .collect();
    let unresolved = REASONS
        .into_iter()
        .enumerate()
        .map(|(at, reason)| UnresolvedReference {
            kind: EDGE_KINDS[at],
            name: format!("missing{at}.i"),
            reason,
            span: span(at),
            include_site: span(at / 2),
        })
        .collect();
    FilePart::from_data(FilePartData {
        file: PathBuf::from(file),
        rows,
        named: 11,
        unnameable: vec![(EdgeKind::ClassReference, "acme.lost".to_owned())],
        unresolved,
        degraded: Some(DEGRADED.to_vec()),
        dynamic: dynamic(),
    })
}

fn builtin() -> Option<Box<BuiltinKept>> {
    let catalog = Catalog::shipped();
    Some(Box::new(BuiltinKept {
        types: catalog.types().step_by(7).take(3).collect(),
        members: catalog.members().step_by(11).take(5).collect(),
    }))
}

/// A file with every fact, and a file with none, with a record of each kind.
fn stored(scanned: bool) -> Stored {
    let paths = ["/w/a.p", "/w/b.p", "/w/shared.i", "/w/gone.i", "/w/sub"];
    let text = |tokens| Read::Text {
        hash: [7; 32],
        tokens,
    };
    let record = |read, absent, listed| Record {
        read,
        absent,
        listed,
    };
    let empty = FilePart::from_data(FilePartData {
        file: PathBuf::from("/w/b.p"),
        rows: Vec::new(),
        named: 0,
        unnameable: Vec::new(),
        unresolved: Vec::new(),
        degraded: None,
        dynamic: DynamicCalls::default(),
    });
    let file = |id, part, symbols: Vec<_>, builtin, inputs: &[u32], shared: &[&str]| StoredFile {
        id,
        file: Arc::new(KeptFile {
            part,
            symbols: symbols.into(),
            builtin,
            usage: None,
        }),
        inputs: inputs.into(),
        shared: scanned.then(|| shared.iter().map(|name| IndexName::new(name)).collect()),
    };
    Stored {
        paths: paths.iter().map(PathBuf::from).collect(),
        records: vec![
            record(text(Some([9; 32])), false, None),
            record(text(None), false, None),
            record(Read::Exists, false, None),
            record(Read::No, true, None),
            record(Read::No, false, Some([5; 32])),
        ],
        files: vec![
            file(
                0,
                part("/w/a.p"),
                symbols("/w/a.p"),
                builtin(),
                &[0, 2, 3, 4],
                &["Cust-Buffer", "g-total"],
            ),
            file(1, empty, Vec::new(), None, &[1], &[]),
        ],
        scanned,
    }
}

/// What two stored passes hold, compared fact by fact.
fn assert_same(left: &Stored, right: &Stored) {
    assert_eq!(left.paths, right.paths);
    assert_eq!(left.records, right.records);
    assert_eq!(left.scanned, right.scanned);
    assert_eq!(left.files.len(), right.files.len());
    for (left, right) in left.files.iter().zip(&right.files) {
        assert_eq!(left.id, right.id);
        assert_eq!(left.inputs, right.inputs);
        let written = |file: &StoredFile| {
            file.shared.as_ref().map(|names| {
                names
                    .iter()
                    .map(|name| name.as_written().to_owned())
                    .collect::<Vec<_>>()
            })
        };
        assert_eq!(written(left), written(right));
        let (a, b) = (&left.file, &right.file);
        assert_eq!(a.symbols, b.symbols);
        let ids = |kept: &KeptFile| {
            kept.builtin
                .as_ref()
                .map(|kept| (kept.types.clone(), kept.members.clone()))
        };
        assert_eq!(ids(a), ids(b));
        let a = a.part.view().expect("an analysed file");
        let b = b.part.view().expect("an analysed file");
        assert_eq!(a.file, b.file);
        assert_eq!(a.rows, b.rows);
        assert_eq!(a.named, b.named);
        assert_eq!(a.unnameable, b.unnameable);
        assert_eq!(a.unresolved, b.unresolved);
        assert_eq!(a.degraded, b.degraded);
        assert_eq!(a.dynamic, b.dynamic);
    }
}

#[test]
fn the_facts_of_a_pass_come_back() {
    for scanned in [false, true] {
        let written = stored(scanned);
        let bytes = encode(&written).expect("facts that can be written");
        let read = decode(&bytes).expect("the bytes that were written");
        assert_same(&written, &read);
        assert_eq!(reencode(&bytes), Some(Some(bytes)));
    }
}

// Each flag of the dynamic calls has its own bit: a flag that is set alone comes back alone.
#[test]
fn each_flag_of_the_dynamic_calls_comes_back_alone() {
    let setters: [fn(&mut DynamicCalls); 12] = [
        |calls| calls.run_value = true,
        |calls| calls.dynamic_new = true,
        |calls| calls.dynamic_invoke = true,
        |calls| calls.dynamic_property = true,
        |calls| calls.reflection = true,
        |calls| calls.member_reflection = true,
        |calls| calls.subscribed_computed = true,
        |calls| calls.dynamic_function = true,
        |calls| calls.dynamic_function_computed = true,
        |calls| calls.unfollowed_any = true,
        |calls| calls.adds_super_procedure = true,
        |calls| calls.event_computed = true,
    ];
    for set_one in setters {
        let mut calls = DynamicCalls::default();
        set_one(&mut calls);
        let mut w = Writer::default();
        w.dynamic(&calls).expect("calls that can be written");
        let mut r = Reader {
            pool: &w.pool,
            records: &w.records,
        };
        assert_eq!(r.dynamic(), Some(calls));
    }
}

#[test]
fn bytes_that_are_cut_or_have_more_give_nothing() {
    let bytes = encode(&stored(true)).expect("facts that can be written");
    for end in 0..bytes.len() {
        assert!(decode(&bytes[..end]).is_none(), "{end} of {}", bytes.len());
    }
    let mut longer = bytes.clone();
    longer.push(0);
    assert!(decode(&longer).is_none());
}

#[test]
fn another_magic_value_or_version_gives_nothing() {
    let bytes = encode(&stored(false)).expect("facts that can be written");
    for at in 0..MAGIC.len() + 4 {
        let mut other = bytes.clone();
        other[at] ^= 1;
        assert!(decode(&other).is_none(), "byte {at}");
    }
}

// The hash of the file finds damage before the codec reads it. This is for a file that was
// made to pass the hash: a changed byte gives nothing, or facts that are whole.
#[test]
fn a_changed_byte_never_panics() {
    let bytes = encode(&stored(true)).expect("facts that can be written");
    for at in 0..bytes.len() {
        for bits in [1, 0x80, 0xff] {
            let mut other = bytes.clone();
            other[at] ^= bits;
            let Some(again) = reencode(&other) else {
                continue;
            };
            let again = again.expect("facts that were read can be written");
            assert_eq!(reencode(&again), Some(Some(again)), "byte {at}");
        }
    }
}

// An id past the end of its table is refused, so no reader of the facts indexes past it.
#[test]
fn an_id_outside_its_table_gives_nothing() {
    let mut outside = stored(false);
    outside.files[1].inputs = [1, 9].into();
    let bytes = encode(&outside).expect("the writer does not check ids");
    assert!(decode(&bytes).is_none());

    let mut without_itself = stored(false);
    without_itself.files[1].inputs = [2].into();
    let bytes = encode(&without_itself).expect("the writer does not check ids");
    assert!(decode(&bytes).is_none());

    let mut twice = stored(false);
    twice.files[1].id = 0;
    twice.files[1].inputs = [0].into();
    let bytes = encode(&twice).expect("the writer does not check ids");
    assert!(decode(&bytes).is_none());
}
