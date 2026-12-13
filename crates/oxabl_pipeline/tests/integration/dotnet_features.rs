//! A catalog of .NET types through the public pipeline: type and member
//! completion, hover, and the findings of a lint run, with the catalog and
//! without it. The text, the catalog and the configuration are the inputs;
//! the engines are the program under test.

use std::path::PathBuf;
use std::sync::Arc;

use oxabl_dotnet::{
    DotnetCatalog, DotnetMember, DotnetMemberKind, DotnetParam, DotnetType, DotnetTypeKind,
    ParamMode,
};
use oxabl_pipeline::completion::{
    CompletionBase, CompletionList, CompletionRequest, FreshListing, complete,
};
use oxabl_pipeline::{DotnetTypes, LintPipeline, PipelineConfig};
use oxabl_style::KeywordCase;
use oxabl_workspace::InMemoryFileSystem;

fn member(name: &str, kind: DotnetMemberKind, return_type: Option<&str>) -> DotnetMember {
    DotnetMember {
        name: name.to_string(),
        kind,
        is_static: false,
        return_type: return_type.map(str::to_string),
        params: Vec::new(),
        read_only: false,
        write_only: false,
    }
}

fn param(name: &str, type_name: &str) -> DotnetParam {
    DotnetParam {
        name: name.to_string(),
        type_name: type_name.to_string(),
        mode: ParamMode::Input,
    }
}

fn class(name: &str, inherits: Option<&str>, members: Vec<DotnetMember>) -> DotnetType {
    DotnetType {
        name: name.to_string(),
        kind: DotnetTypeKind::Class,
        type_params: Vec::new(),
        inherits: inherits.map(str::to_string),
        implements: Vec::new(),
        is_final: false,
        assembly: "System.Windows.Forms".to_string(),
        members,
    }
}

/// `Form : Control : Component : Object`, `Button : Control`, `System.String`
/// with a static method, an enum, and an interface.
fn catalog() -> DotnetCatalog {
    let mut show = member("Show", DotnetMemberKind::Method, Some("VOID"));
    show.params = vec![param("owner", "System.Windows.Forms.Control")];
    let show_plain = member("Show", DotnetMemberKind::Method, Some("VOID"));
    let mut text = member("Text", DotnetMemberKind::Property, Some("CHARACTER"));
    text.read_only = false;
    let mut is_null = member("IsNullOrEmpty", DotnetMemberKind::Method, Some("LOGICAL"));
    is_null.is_static = true;
    is_null.params = vec![param("value", "CHARACTER")];
    let mut day = class("System.DayOfWeek", Some("System.Enum"), vec![]);
    day.kind = DotnetTypeKind::Enum;
    let mut monday = member(
        "Monday",
        DotnetMemberKind::EnumValue,
        Some("System.DayOfWeek"),
    );
    monday.is_static = true;
    day.members.push(monday);
    let mut idisposable = class(
        "System.IDisposable",
        None,
        vec![member("Dispose", DotnetMemberKind::Method, Some("VOID"))],
    );
    idisposable.kind = DotnetTypeKind::Interface;
    let mut control = class(
        "System.Windows.Forms.Control",
        Some("System.ComponentModel.Component"),
        vec![
            text,
            show,
            show_plain,
            member(
                "Click",
                DotnetMemberKind::Event,
                Some("System.EventHandler"),
            ),
            member(
                "Parent",
                DotnetMemberKind::Property,
                Some("System.Windows.Forms.Control"),
            ),
        ],
    );
    control.implements.push("System.IDisposable".to_string());
    DotnetCatalog::new(
        vec!["System.Windows.Forms".to_string(), "mscorlib".to_string()],
        vec![
            class(
                "System.Windows.Forms.Form",
                Some("System.Windows.Forms.Control"),
                vec![
                    member("Close", DotnetMemberKind::Method, Some("VOID")),
                    member(
                        "Owner",
                        DotnetMemberKind::Property,
                        Some("System.Windows.Forms.Form"),
                    ),
                ],
            ),
            class(
                "System.Windows.Forms.Button",
                Some("System.Windows.Forms.Control"),
                vec![],
            ),
            control,
            class(
                "System.ComponentModel.Component",
                Some("System.Object"),
                vec![],
            ),
            class(
                "System.Object",
                None,
                vec![member(
                    "ToString",
                    DotnetMemberKind::Method,
                    Some("CHARACTER"),
                )],
            ),
            class("System.EventHandler", Some("System.Object"), vec![]),
            class("System.Enum", Some("System.Object"), vec![]),
            idisposable,
            day,
            class("System.String", Some("System.Object"), vec![is_null]),
        ],
    )
    .unwrap()
}

fn config(with_catalog: bool) -> PipelineConfig {
    PipelineConfig {
        include_paths: vec![PathBuf::from("/ws")],
        dotnet: with_catalog.then(|| Arc::new(DotnetTypes::new(catalog()))),
        ..PipelineConfig::default()
    }
}

const PATH: &str = "/ws/main.p";

/// The completion at the `|` of `marked`, over a base of the text.
fn ask(with_catalog: bool, marked: &str) -> Option<CompletionList> {
    let at = marked.find('|').expect("a cursor");
    let text = marked.replacen('|', "", 1);
    let fs = InMemoryFileSystem::new();
    let config = config(with_catalog);
    let path = PathBuf::from(PATH);
    let run = LintPipeline::new(&config, &fs).with_define_record(true);
    let handle = run.with_file(&path);
    let expansion = handle.expand(&text);
    let model = Arc::new(
        handle
            .navigation_model(&expansion)
            .expect("it preprocesses"),
    );
    let none = |_| None;
    let navigation = handle
        .navigation_with(&expansion, model, &none)
        .expect("it preprocesses");
    let base = CompletionBase {
        navigation: &navigation,
        text: &text,
        fragment: false,
        stale: false,
        tokens: None,
        classes: None,
        callees: None,
    };
    let request = CompletionRequest {
        text: &text,
        offset: u32::try_from(at).unwrap(),
        path: &path,
        keyword_case: KeywordCase::Uppercase,
        snippets: false,
        call_arguments: Default::default(),
        trigger: None,
        config: &config,
        listing: &FreshListing(&fs),
        classes: None,
        relations: None,
    };
    complete(&request, Some(&base))
}

fn labels(list: &CompletionList) -> Vec<&str> {
    let mut labels: Vec<&str> = list.items.iter().map(|item| item.label.as_str()).collect();
    labels.sort_unstable();
    labels
}

fn detail<'a>(list: &'a CompletionList, label: &str) -> &'a str {
    list.items
        .iter()
        .find(|item| item.label == label)
        .and_then(|item| item.detail.as_deref())
        .unwrap_or_else(|| panic!("no item {label}: {:?}", labels(list)))
}

const FORM: &str = "DEFINE VARIABLE oForm AS System.Windows.Forms.Form NO-UNDO.\n";

#[test]
fn a_type_position_offers_the_types_of_the_catalog() {
    let list = ask(
        true,
        "USING System.Windows.Forms.*.\nDEFINE VARIABLE b AS Bu|",
    )
    .unwrap();
    assert!(labels(&list).contains(&"Button"), "{:?}", labels(&list));
    // The catalog's other types are offered written qualified or with a `USING`.
    assert!(
        list.incomplete,
        "a .NET type the catalog lacks is not listed"
    );
    let none = ask(
        false,
        "USING System.Windows.Forms.*.\nDEFINE VARIABLE b AS Bu|",
    )
    .unwrap();
    assert!(!labels(&none).contains(&"Button"));
}

#[test]
fn a_qualified_prefix_lists_the_types_below_it_and_using_offers_the_star() {
    let list = ask(true, "DEFINE VARIABLE b AS System.Windows.Forms.|").unwrap();
    assert_eq!(
        labels(&list),
        [
            "System.Windows.Forms.Button",
            "System.Windows.Forms.Control",
            "System.Windows.Forms.Form"
        ]
    );
    let using = ask(true, "USING System.Windows.Forms.|").unwrap();
    assert!(labels(&using).contains(&"System.Windows.Forms.*"));
    assert!(
        ask(false, "DEFINE VARIABLE b AS System.Windows.Forms.|")
            .is_none_or(|l| l.items.is_empty())
    );
}

#[test]
fn new_offers_classes_and_not_interfaces_or_enums() {
    let list = ask(true, "USING System.*.\nUSING System.Windows.Forms.*.\nDEFINE VARIABLE o AS System.Windows.Forms.Form NO-UNDO.\no = NEW |").unwrap();
    let names = labels(&list);
    assert!(names.contains(&"Button"), "{names:?}");
    assert!(!names.contains(&"IDisposable"), "{names:?}");
    assert!(!names.contains(&"DayOfWeek"), "{names:?}");
}

#[test]
fn members_of_a_value_are_its_own_inherited_and_interface_members_and_no_statics() {
    let list = ask(true, &format!("{FORM}oForm:|")).unwrap();
    let names = labels(&list);
    for expected in [
        "Close", "Owner", "Text", "Show", "Click", "Parent", "Dispose", "ToString",
    ] {
        assert!(names.contains(&expected), "{expected} in {names:?}");
    }
    assert!(!names.contains(&"IsNullOrEmpty"));
    assert!(!list.incomplete, "the catalog holds every base type");
    assert!(detail(&list, "Show").contains("(+1 overload)"));
    assert!(detail(&list, "Close").starts_with("METHOD VOID"));
    assert_eq!(detail(&list, "Text"), "CHARACTER");
    assert_eq!(detail(&list, "Click"), "EVENT System.EventHandler");
}

#[test]
fn the_static_members_come_after_the_type_name() {
    let list = ask(true, "USING System.*.\nMESSAGE System.String:|").unwrap();
    assert_eq!(labels(&list), ["IsNullOrEmpty"]);
    assert_eq!(
        detail(&list, "IsNullOrEmpty"),
        "METHOD STATIC LOGICAL (CHARACTER)"
    );
    let by_using = ask(true, "USING System.*.\nMESSAGE DayOfWeek:|").unwrap();
    assert!(by_using.items.is_empty() || labels(&by_using).contains(&"Monday"));
}

#[test]
fn a_chain_follows_the_type_a_member_returns() {
    let list = ask(true, &format!("{FORM}oForm:Owner:|")).unwrap();
    assert!(labels(&list).contains(&"Close"), "{:?}", labels(&list));
    let through_parent = ask(true, &format!("{FORM}oForm:Parent:|")).unwrap();
    assert!(labels(&through_parent).contains(&"Text"));
    assert!(
        !labels(&through_parent).contains(&"Close"),
        "Parent is a Control"
    );
}

#[test]
fn without_a_catalog_there_are_no_net_members() {
    let list = ask(false, &format!("{FORM}oForm:|"));
    assert!(list.is_none_or(|l| l.items.is_empty()));
}

#[test]
fn a_type_with_a_base_the_catalog_lacks_gives_an_incomplete_list() {
    let mut partial = class(
        "Vendor.Grid",
        Some("Vendor.Missing"),
        vec![member("Rows", DotnetMemberKind::Property, Some("INTEGER"))],
    );
    partial.assembly = "Vendor".to_string();
    let config = PipelineConfig {
        include_paths: vec![PathBuf::from("/ws")],
        dotnet: Some(Arc::new(DotnetTypes::new(
            DotnetCatalog::new(vec![], vec![partial]).unwrap(),
        ))),
        ..PipelineConfig::default()
    };
    let text = "DEFINE VARIABLE g AS Vendor.Grid NO-UNDO.\ng:";
    let fs = InMemoryFileSystem::new();
    let path = PathBuf::from(PATH);
    let run = LintPipeline::new(&config, &fs).with_define_record(true);
    let handle = run.with_file(&path);
    let expansion = handle.expand(text);
    let model = Arc::new(
        handle
            .navigation_model(&expansion)
            .expect("it preprocesses"),
    );
    let none = |_| None;
    let navigation = handle
        .navigation_with(&expansion, model, &none)
        .expect("it preprocesses");
    let base = CompletionBase {
        navigation: &navigation,
        text,
        fragment: false,
        stale: false,
        tokens: None,
        classes: None,
        callees: None,
    };
    let request = CompletionRequest {
        text,
        offset: u32::try_from(text.len()).unwrap(),
        path: &path,
        keyword_case: KeywordCase::Uppercase,
        snippets: false,
        call_arguments: Default::default(),
        trigger: None,
        config: &config,
        listing: &FreshListing(&fs),
        classes: None,
        relations: None,
    };
    let list = complete(&request, Some(&base)).unwrap();
    assert_eq!(labels(&list), ["Rows"]);
    assert!(list.incomplete);
}

/// Hover at the `|` of `marked`.
fn hover(with_catalog: bool, marked: &str) -> Option<String> {
    let at = marked.find('|').expect("a cursor");
    let text = marked.replacen('|', "", 1);
    let fs = InMemoryFileSystem::new();
    let config = config(with_catalog);
    let path = PathBuf::from(PATH);
    let run = LintPipeline::new(&config, &fs).with_define_record(true);
    let handle = run.with_file(&path);
    let expansion = handle.expand(&text);
    let model = Arc::new(
        handle
            .navigation_model(&expansion)
            .expect("it preprocesses"),
    );
    let none = |_| None;
    let navigation = handle
        .navigation_with(&expansion, model, &none)
        .expect("it preprocesses");
    navigation
        .hover(&path, u32::try_from(at).unwrap())
        .map(|hover| hover.contents)
}

#[test]
fn hover_on_a_member_shows_its_signature_and_where_it_is_declared() {
    let source = format!("{FORM}oForm:Sh|ow().\n");
    let text = hover(true, &source).expect("a hover");
    assert!(
        text.contains("METHOD PUBLIC VOID Show(INPUT owner AS System.Windows.Forms.Control)"),
        "{text}"
    );
    assert!(
        text.contains("METHOD PUBLIC VOID Show()"),
        "the overload is shown: {text}"
    );
    assert!(text.contains("System.Windows.Forms.Control"), "{text}");
    assert!(text.contains("assembly `System.Windows.Forms`"), "{text}");
    assert!(hover(false, &source).is_none() || !hover(false, &source).unwrap().contains("Show("));
}

#[test]
fn hover_on_a_property_a_static_member_and_a_type_name() {
    let property = hover(true, &format!("{FORM}MESSAGE oForm:Te|xt.\n")).expect("a hover");
    assert!(
        property.contains("PROPERTY PUBLIC CHARACTER Text"),
        "{property}"
    );
    let statik = hover(
        true,
        "USING System.*.\nMESSAGE System.String:IsNull|OrEmpty(\"x\").\n",
    )
    .expect("a hover");
    assert!(
        statik.contains("METHOD PUBLIC STATIC LOGICAL IsNullOrEmpty(INPUT value AS CHARACTER)"),
        "{statik}"
    );
    let ty = hover(
        true,
        "DEFINE VARIABLE oForm AS System.Windows.Forms.F|orm NO-UNDO.\n",
    )
    .expect("a hover");
    assert!(
        ty.contains("CLASS System.Windows.Forms.Form INHERITS System.Windows.Forms.Control"),
        "{ty}"
    );
    assert!(
        ty.contains(".NET class in assembly `System.Windows.Forms`"),
        "{ty}"
    );
    let by_using = hover(
        true,
        "USING System.Windows.Forms.*.\nDEFINE VARIABLE b AS Bu|tton NO-UNDO.\n",
    )
    .expect("a hover");
    assert!(
        by_using.contains("CLASS System.Windows.Forms.Button"),
        "{by_using}"
    );
}

/// The codes of the findings of a lint run over `text`.
fn findings(with_catalog: bool, text: &str) -> Vec<(String, String)> {
    let fs = InMemoryFileSystem::new();
    let config = config(with_catalog);
    let run = LintPipeline::new(&config, &fs);
    let result = run.with_file(PathBuf::from(PATH)).run(text);
    result
        .diagnostics()
        .all()
        .map(|found| {
            (
                found.diagnostic.code.0.to_string(),
                found.diagnostic.message.clone(),
            )
        })
        .collect()
}

const PROGRAM: &str = "USING System.Windows.Forms.*.
DEFINE VARIABLE oForm AS System.Windows.Forms.Form NO-UNDO.
DEFINE VARIABLE oButton AS Button NO-UNDO.
oForm = NEW System.Windows.Forms.Form().
oButton = NEW Button().
oForm:Text = \"hello\".
oForm:Show().
oButton:Click:Subscribe(\"OnClick\").
";

#[test]
fn a_known_net_class_has_no_undefined_symbol_and_its_members_resolve() {
    let found = findings(true, PROGRAM);
    assert!(
        found
            .iter()
            .all(|(code, _)| code != "LINT0001" && code != "SEM0004"),
        "{found:?}"
    );
}

#[test]
fn an_unknown_member_of_a_known_class_is_one_finding_and_no_catalog_means_none() {
    let source = format!("{PROGRAM}oForm:NoSuchMember().\n");
    let with = findings(true, &source);
    let unknown: Vec<_> = with.iter().filter(|(code, _)| code == "SEM0004").collect();
    assert_eq!(unknown.len(), 1, "{with:?}");
    assert!(unknown[0].1.contains("NoSuchMember"));
    let without = findings(false, &source);
    assert!(
        without
            .iter()
            .all(|(code, _)| code != "SEM0004" && code != "LINT0001"),
        "{without:?}"
    );
}

#[test]
fn fail_closed_no_catalog_means_no_undefined_symbol_for_dotnet_names() {
    let source = "USING System.Windows.Forms.*.
USING Infragistics.Win.UltraWinGrid.*.
USING Telerik.WinControls.UI.*.
DEFINE VARIABLE oForm AS System.Windows.Forms.Form NO-UNDO.
DEFINE VARIABLE oGrid AS UltraGrid NO-UNDO.
DEFINE VARIABLE oRad AS RadGridView NO-UNDO.
oForm = NEW System.Windows.Forms.Form().
oGrid = NEW UltraGrid().
oRad = NEW RadGridView().
MESSAGE oForm:Text oGrid:Rows oRad:Rows System.String:IsNullOrEmpty(\"x\").
";
    for with_catalog in [false, true] {
        let found = findings(with_catalog, source);
        assert!(
            found.iter().all(|(code, _)| code != "LINT0001"),
            "catalog={with_catalog}: {found:?}"
        );
    }
}
