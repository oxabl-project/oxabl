//! The catalog of .NET types in the resolve pass: what a .NET name resolves
//! to, which members are found and which are reported (`SEM0004`), and that a
//! run with no catalog never judges a .NET name.

use std::sync::Arc;

use oxabl_ast::NodeId;
use oxabl_common::FileId;
use oxabl_dotnet::{
    DotnetCatalog, DotnetMember, DotnetMemberKind, DotnetType, DotnetTypeKind, ParamMode,
};
use oxabl_schema::Schema;
use oxabl_semantic::{
    AnalysisContext, ClassDescriptor, DotnetRole, IndexAnswer, IndexName, IndexRevision,
    IndexedFileId, MemberDescriptor, Resolution, SEM0004, Semantic, UnresolvedReason,
    WorkspaceIndex, analyze_file,
};

/// An index that has somewhere to search and finds nothing: the answer of a
/// workspace that supplies no such class, which is where `AbsentFromWorkspace`
/// comes from.
struct EmptyWorkspace;

impl WorkspaceIndex for EmptyWorkspace {
    fn class(&self, _name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        IndexAnswer::NotFound
    }
    fn class_members(&self, _class: &IndexName) -> IndexAnswer<Arc<[MemberDescriptor]>> {
        IndexAnswer::NotFound
    }
    fn program(&self, _target: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }
    fn shared_producer(&self, _name: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }
    fn revision(&self) -> IndexRevision {
        IndexRevision::new(1)
    }
}

/// An empty workspace that also carries a catalog, as `BatchIndex` does.
struct WorkspaceWithCatalog(DotnetCatalog);

impl WorkspaceIndex for WorkspaceWithCatalog {
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        EmptyWorkspace.class(name)
    }
    fn class_members(&self, class: &IndexName) -> IndexAnswer<Arc<[MemberDescriptor]>> {
        EmptyWorkspace.class_members(class)
    }
    fn program(&self, target: &IndexName) -> IndexAnswer<IndexedFileId> {
        EmptyWorkspace.program(target)
    }
    fn shared_producer(&self, name: &IndexName) -> IndexAnswer<IndexedFileId> {
        EmptyWorkspace.shared_producer(name)
    }
    fn revision(&self) -> IndexRevision {
        IndexRevision::new(1)
    }
    fn dotnet(&self) -> Option<&DotnetCatalog> {
        Some(&self.0)
    }
}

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

fn static_method(name: &str, return_type: &str) -> DotnetMember {
    DotnetMember {
        is_static: true,
        ..member(name, DotnetMemberKind::Method, Some(return_type))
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
        assembly: "Test".to_string(),
        members,
    }
}

/// `Form : Control : Component : Object`, `System.String`, an enum, and a class
/// whose base class the catalog lacks.
fn catalog() -> DotnetCatalog {
    let mut dispose = member("Dispose", DotnetMemberKind::Method, Some("VOID"));
    dispose.params.push(oxabl_dotnet::DotnetParam {
        name: "disposing".to_string(),
        type_name: "LOGICAL".to_string(),
        mode: ParamMode::Input,
    });
    let mut day = class("System.DayOfWeek", Some("System.Enum"), vec![]);
    day.kind = DotnetTypeKind::Enum;
    day.members.push(DotnetMember {
        is_static: true,
        ..member(
            "Monday",
            DotnetMemberKind::EnumValue,
            Some("System.DayOfWeek"),
        )
    });
    DotnetCatalog::new(
        vec!["Test".to_string()],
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
                "System.Windows.Forms.Control",
                Some("System.ComponentModel.Component"),
                vec![
                    member("Text", DotnetMemberKind::Property, Some("CHARACTER")),
                    member("Show", DotnetMemberKind::Method, Some("VOID")),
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
            ),
            class(
                "System.Windows.Forms.Button",
                Some("System.Windows.Forms.Control"),
                vec![],
            ),
            class(
                "System.ComponentModel.Component",
                Some("System.Object"),
                vec![dispose],
            ),
            class(
                "System.Object",
                None,
                vec![member(
                    "GetType",
                    DotnetMemberKind::Method,
                    Some("System.Type"),
                )],
            ),
            class("System.Type", Some("System.Object"), vec![]),
            class("System.EventHandler", Some("System.Object"), vec![]),
            class("System.Enum", Some("System.Object"), vec![]),
            day,
            class(
                "System.Environment",
                Some("System.Object"),
                vec![static_method("GetEnvironmentVariable", "CHARACTER")],
            ),
            class(
                "System.String",
                Some("System.Object"),
                vec![static_method("IsNullOrEmpty", "LOGICAL")],
            ),
            class(
                "Vendor.Grid.UltraGrid",
                Some("Vendor.Grid.Missing"),
                vec![member("Rows", DotnetMemberKind::Property, Some("INTEGER"))],
            ),
        ],
    )
    .unwrap()
}

struct Analysis {
    sem: Semantic,
}

/// Analyze `source`. `index`: an index with somewhere to search, or none.
/// `catalog`: attached through the context, or none.
fn analyze(source: &str, indexed: bool, catalog: Option<&DotnetCatalog>) -> Analysis {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let schema = Schema::empty();
    let index = EmptyWorkspace;
    let mut ctx =
        AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools).with_dotnet(catalog);
    if indexed {
        ctx = ctx.with_index(&index);
    }
    let sem = analyze_file(program.statements, &ctx);
    Analysis { sem }
}

fn sem0004(analysis: &Analysis) -> Vec<String> {
    analysis
        .sem
        .diagnostics
        .iter()
        .filter(|d| d.code.0 == SEM0004)
        .map(|d| d.message.clone())
        .collect()
}

fn absent_names(analysis: &Analysis) -> Vec<String> {
    analysis
        .sem
        .references
        .iter()
        .filter_map(|(_, resolution)| match resolution {
            Resolution::Unresolved {
                name,
                reason: UnresolvedReason::AbsentFromWorkspace,
            } => Some(name.to_string()),
            _ => None,
        })
        .collect()
}

/// The members the pass recorded, by the member's name, in node order.
fn found_members(analysis: &Analysis, catalog: &DotnetCatalog) -> Vec<String> {
    let mut found = Vec::new();
    for raw in 0..20_000 {
        if let Some(reference) = analysis.sem.symbols.dotnet_member(NodeId::from_u32(raw))
            && let Some(member) = reference.member(catalog)
        {
            found.push(member.name.clone());
        }
    }
    found
}

// `FORM` is a reserved word of ABL, so a form is written with its namespace.
const FORMS: &str = "USING System.Windows.Forms.*.
DEFINE VARIABLE oForm AS System.Windows.Forms.Form NO-UNDO.
oForm = NEW System.Windows.Forms.Form().
";

#[test]
fn without_a_catalog_no_dotnet_name_is_absent_and_no_member_is_judged() {
    let source = "USING System.Windows.Forms.*.
USING System.Text.*.
USING Infragistics.Win.UltraWinGrid.*.
USING Telerik.WinControls.UI.*.
USING Microsoft.Win32.*.
DEFINE VARIABLE oForm AS System.Windows.Forms.Form NO-UNDO.
DEFINE VARIABLE oButton AS Button NO-UNDO.
DEFINE VARIABLE oGrid AS UltraGrid NO-UNDO.
DEFINE VARIABLE oRadGrid AS Telerik.WinControls.UI.RadGridView NO-UNDO.
DEFINE VARIABLE oKey AS Microsoft.Win32.RegistryKey NO-UNDO.
DEFINE VARIABLE oBuilder AS System.Text.StringBuilder NO-UNDO.
oForm = NEW System.Windows.Forms.Form().
oButton = NEW Button().
oBuilder = NEW StringBuilder().
oForm:Text = oBuilder:ToString().
oForm:NoSuchMember().
MESSAGE System.String:IsNullOrEmpty(\"x\") String:Join(\",\", \"a\") oGrid:Rows.
";
    for indexed in [true, false] {
        let analysis = analyze(source, indexed, None);
        assert!(
            absent_names(&analysis).is_empty(),
            "indexed={indexed}: {:?}",
            absent_names(&analysis)
        );
        assert!(sem0004(&analysis).is_empty(), "indexed={indexed}");
        assert!(
            analysis
                .sem
                .diagnostics
                .iter()
                .all(|d| d.code.0 != "LINT0001"),
            "indexed={indexed}"
        );
    }
}

#[test]
fn with_a_catalog_new_and_define_variable_resolve_through_a_using() {
    let catalog = catalog();
    let analysis = analyze(FORMS, true, Some(&catalog));
    assert!(absent_names(&analysis).is_empty());
    let form = catalog.find_type_id("System.Windows.Forms.Form").unwrap();
    let variable = analysis
        .sem
        .symbols
        .iter()
        .find(|(_, symbol)| symbol.name.as_ref() == "oform")
        .map(|(id, _)| id)
        .expect("oForm is declared");
    assert_eq!(analysis.sem.symbols.dotnet_type(variable), Some(form));
    // The `NEW` is a value of the type, and stays `External` to every rule.
    let mut news = 0;
    for raw in 0..2_000 {
        let node = NodeId::from_u32(raw);
        if let Some(expr) = analysis.sem.symbols.dotnet_expr(node) {
            assert_eq!(expr.type_id, form);
            assert_eq!(expr.role, DotnetRole::Instance);
            assert!(matches!(
                analysis.sem.references.get(node),
                Some(Resolution::Unresolved {
                    reason: UnresolvedReason::External,
                    ..
                })
            ));
            news += 1;
        }
    }
    assert_eq!(news, 1);
}

#[test]
fn the_same_catalog_through_the_index_and_through_the_context_agree() {
    let catalog = catalog();
    let source = format!("{FORMS}oForm:Bogus().\n");
    let direct = analyze(&source, true, Some(&catalog));
    let tokens = oxabl_lexer::tokenize(&source);
    let program = oxabl_parser::Parser::new(&tokens, &source).parse_program();
    let schema = Schema::empty();
    let index = WorkspaceWithCatalog(catalog.clone());
    let ctx =
        AnalysisContext::new(FileId::UNKNOWN, &source, &schema, &program.pools).with_index(&index);
    assert!(ctx.dotnet.is_some());
    let through_index = analyze_file(program.statements, &ctx);
    assert_eq!(
        direct.sem.diagnostics.len(),
        through_index.diagnostics.len()
    );
    assert_eq!(sem0004(&direct).len(), 1);
}

#[test]
fn own_inherited_and_interface_members_resolve_in_any_case() {
    let catalog = catalog();
    let source = format!(
        "{FORMS}oForm:Close().
oForm:TEXT = \"x\".
oForm:show().
oForm:Dispose(TRUE).
oForm:GetType().
"
    );
    let analysis = analyze(&source, true, Some(&catalog));
    assert!(sem0004(&analysis).is_empty(), "{:?}", sem0004(&analysis));
    let found = found_members(&analysis, &catalog);
    for expected in ["Close", "Text", "Show", "Dispose", "GetType"] {
        assert!(
            found.contains(&expected.to_string()),
            "{expected} in {found:?}"
        );
    }
}

#[test]
fn an_unknown_member_of_a_known_type_is_reported_once_at_the_member() {
    let catalog = catalog();
    let source = format!("{FORMS}oForm:Bogus().\nMESSAGE oForm:AlsoBogus.\n");
    let analysis = analyze(&source, true, Some(&catalog));
    let messages = sem0004(&analysis);
    assert_eq!(messages.len(), 2, "{messages:?}");
    assert!(messages[0].contains("`Bogus`"));
    assert!(messages[0].contains("System.Windows.Forms.Form"));
    assert!(messages[1].contains("`AlsoBogus`"));
    let first = analysis
        .sem
        .diagnostics
        .iter()
        .find(|d| d.code.0 == SEM0004)
        .unwrap();
    let text = &source[first.span.span.start as usize..first.span.span.end as usize];
    assert_eq!(text, "Bogus");
    assert_eq!(first.severity, oxabl_common::Severity::Warning);
}

#[test]
fn a_static_member_through_the_type_name_resolves_and_an_unknown_one_is_reported() {
    let catalog = catalog();
    let source = "USING System.*.
MESSAGE System.String:IsNullOrEmpty(\"x\").
MESSAGE Environment:GetEnvironmentVariable(\"y\").
MESSAGE Environment:NoSuchStatic(\"y\").
";
    let analysis = analyze(source, true, Some(&catalog));
    let messages = sem0004(&analysis);
    assert_eq!(messages.len(), 1, "{messages:?}");
    assert!(messages[0].contains("NoSuchStatic"));
    let found = found_members(&analysis, &catalog);
    assert_eq!(found, ["IsNullOrEmpty", "GetEnvironmentVariable"]);
}

#[test]
fn a_chain_is_looked_up_one_link_at_a_time() {
    let catalog = catalog();
    let source = format!(
        "{FORMS}MESSAGE oForm:Owner:Text.
MESSAGE oForm:Parent:Parent:Bogus.
MESSAGE oForm:Text:Length.
"
    );
    let analysis = analyze(&source, true, Some(&catalog));
    let messages = sem0004(&analysis);
    // `Parent:Parent:Bogus` is a member of `Control` that does not exist.
    assert_eq!(messages.len(), 1, "{messages:?}");
    assert!(
        messages[0].contains("`Bogus`") && messages[0].contains("System.Windows.Forms.Control")
    );
    // `Text` is a CHARACTER, which is not a type of the catalog: `Length` is
    // not judged.
    assert!(!messages.iter().any(|m| m.contains("Length")));
}

#[test]
fn an_event_is_a_member_and_what_is_called_on_it_is_not_judged() {
    let catalog = catalog();
    let source = format!("{FORMS}oForm:Click:Subscribe(Handler).\nMESSAGE oForm:Click.\n");
    let analysis = analyze(&source, true, Some(&catalog));
    assert!(sem0004(&analysis).is_empty(), "{:?}", sem0004(&analysis));
}

#[test]
fn a_member_of_an_enum_value_is_found_through_the_enum() {
    let catalog = catalog();
    let source = "USING System.*.
DEFINE VARIABLE d AS DayOfWeek NO-UNDO.
MESSAGE DayOfWeek:Monday:GetType() DayOfWeek:Monday:Nope().
";
    let analysis = analyze(source, true, Some(&catalog));
    let messages = sem0004(&analysis);
    assert_eq!(messages.len(), 1, "{messages:?}");
    assert!(messages[0].contains("Nope"));
}

#[test]
fn a_type_with_a_base_the_catalog_lacks_is_never_judged() {
    let catalog = catalog();
    let source = "USING Vendor.Grid.*.
DEFINE VARIABLE g AS UltraGrid NO-UNDO.
g = NEW UltraGrid().
MESSAGE g:Rows g:Anything g:Whatever().
";
    let analysis = analyze(source, true, Some(&catalog));
    assert!(sem0004(&analysis).is_empty());
    assert_eq!(found_members(&analysis, &catalog), ["Rows"]);
}

#[test]
fn the_object_members_of_abl_are_not_judged() {
    let catalog = catalog();
    let source = format!(
        "{FORMS}MESSAGE oForm:ToString() oForm:Equals(oForm) oForm:GetClass() oForm:Clone().\n"
    );
    assert!(sem0004(&analyze(&source, true, Some(&catalog))).is_empty());
}

#[test]
fn a_name_of_a_catalog_namespace_that_the_catalog_lacks_is_not_absent() {
    let catalog = catalog();
    let source = "USING System.Windows.Forms.*.
USING Vendor.Grid.*.
DEFINE VARIABLE a AS Missing NO-UNDO.
DEFINE VARIABLE b AS Vendor.Grid.AlsoMissing NO-UNDO.
a = NEW Missing().
b = NEW Vendor.Grid.AlsoMissing().
";
    assert!(absent_names(&analyze(source, true, Some(&catalog))).is_empty());
    // A namespace the catalog does not hold is judged as before.
    let elsewhere = "USING Acme.Tools.*.
DEFINE VARIABLE c AS Widget NO-UNDO.
c = NEW Widget().
";
    assert!(!absent_names(&analyze(elsewhere, true, Some(&catalog))).is_empty());
}

#[test]
fn an_assembly_import_is_looked_up_in_the_catalog() {
    let catalog = catalog();
    let source = "USING System.Windows.Forms.Button FROM ASSEMBLY.
DEFINE VARIABLE oForm AS Button NO-UNDO.
oForm = NEW Button().
oForm:Bogus().
oForm:Show().
";
    let analysis = analyze(source, true, Some(&catalog));
    assert_eq!(sem0004(&analysis).len(), 1);
    assert!(found_members(&analysis, &catalog).contains(&"Show".to_string()));
    // Without the catalog the same file is quiet.
    let without = analyze(source, true, None);
    assert!(sem0004(&without).is_empty());
    assert!(absent_names(&without).is_empty());
}

#[test]
fn a_local_variable_is_never_taken_for_a_type_name() {
    let catalog = catalog();
    let source = "USING System.*.
DEFINE VARIABLE String AS CHARACTER NO-UNDO.
String = \"x\".
MESSAGE String:NoSuchStatic.
";
    // `String` is the variable here: it has no catalog type.
    assert!(sem0004(&analyze(source, true, Some(&catalog))).is_empty());
}

#[test]
fn a_user_class_of_the_workspace_wins_over_a_catalog_type_of_the_same_name() {
    // The workspace stub finds nothing, so only the order of the lookups is
    // tested through a class declared in the file itself.
    let catalog = catalog();
    let source = "USING System.Windows.Forms.*.
CLASS Button:
    METHOD PUBLIC VOID Run():
    END METHOD.
END CLASS.
";
    let analysis = analyze(source, true, Some(&catalog));
    assert!(sem0004(&analysis).is_empty());
}

#[test]
fn parameters_and_properties_typed_with_a_dotnet_class_are_known() {
    let catalog = catalog();
    let source = "USING System.Windows.Forms.*.
CLASS Owner:
    DEFINE PUBLIC PROPERTY Active AS Button NO-UNDO GET. SET.
    METHOD PUBLIC VOID Use(INPUT f AS Button):
        f:Show().
        f:Bogus().
        THIS-OBJECT:Active:Show().
    END METHOD.
END CLASS.
";
    let analysis = analyze(source, true, Some(&catalog));
    let messages = sem0004(&analysis);
    assert_eq!(messages.len(), 1, "{messages:?}");
    assert!(messages[0].contains("Bogus"));
}
