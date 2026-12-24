use std::path::Path;

use oxabl_apimodel::{
    ApiModel, HttpMethod, Input, Route, RouteFile, RouteFileKind, RouteProblemKind, RouteReason,
    SourceKind, build,
};
use oxabl_schema::Schema;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig, WorkspaceConfig};

use super::{ROOT, root_path};

const BASE: &str = "class app.BaseHandler inherits OpenEdge.Web.WebHandler:
  method override protected integer handleDelete(input req as OpenEdge.Web.IWebRequest):
    return 0.
  end method.
end class.
";

const ORDERS: &str = "class app.OrderHandler inherits app.BaseHandler:
  method override protected integer HandleGet(input req as OpenEdge.Web.IWebRequest):
    return 0.
  end method.
  method override protected integer HandlePost(input req as OpenEdge.Web.IWebRequest):
    return 0.
  end method.
end class.
";

const CLASSES: [(&str, &str); 2] = [
    ("src/app/BaseHandler.cls", BASE),
    ("src/app/OrderHandler.cls", ORDERS),
];

fn model(classes: &[(&str, &str)], routes: &[(&str, &str)]) -> ApiModel {
    model_with(classes, routes, "")
}

/// [`model`] with the `[[routes.convention]]` tables of `conventions`.
fn model_with(classes: &[(&str, &str)], routes: &[(&str, &str)], conventions: &str) -> ApiModel {
    let toml = format!("[workspace]\nname = \"w\"\n{conventions}");
    let config = WorkspaceConfig::from_toml(&toml).unwrap_or_else(|error| panic!("{error}"));
    let conventions = config.routes.convention;
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in classes {
        fs.insert(root_path(path), *text);
    }
    let files: Vec<_> = classes.iter().map(|(path, _)| root_path(path)).collect();
    let route_files: Vec<RouteFile> = routes
        .iter()
        .map(|(path, text)| RouteFile {
            path: root_path(path),
            kind: if path.ends_with(".properties") {
                RouteFileKind::Properties
            } else {
                RouteFileKind::Handlers
            },
            text: Ok((*text).to_string()),
        })
        .collect();
    build(&Input {
        root: Path::new(ROOT),
        files: &files,
        fs: &fs,
        include_paths: &[root_path("src")],
        root_relative_paths: &[],
        predefined: &PreprocessorConfig::default(),
        schema: &Schema::empty(),
        case_insensitive_lookup: false,
        threads: 2,
        route_files: &route_files,
        route_conventions: &conventions,
    })
}

fn handlers(entries: &str) -> String {
    format!(r#"{{"version": "2.0", "serviceName": "shop", "handlers": [{entries}]}}"#)
}

/// The route of the one handler entry `entry`.
fn route_of(classes: &[(&str, &str)], entry: &str) -> Route {
    let model = model(classes, &[("shop.handlers", &handlers(entry))]);
    assert!(
        model.route_problems.is_empty(),
        "{:?}",
        model.route_problems
    );
    let [route] = model.routes.as_slice() else {
        panic!("{:?}", model.routes);
    };
    route.clone()
}

/// Each operation as `VERB Class.member`.
fn served(route: &Route) -> Vec<String> {
    route
        .operations
        .iter()
        .map(|op| {
            let verb = op
                .method
                .handler()
                .trim_start_matches("Handle")
                .to_uppercase();
            match (&op.class, &op.member) {
                (Some(class), Some(member)) => format!("{verb} {class}.{member}"),
                _ => format!("{verb} -"),
            }
        })
        .collect()
}

#[test]
fn an_entry_gives_a_route_with_the_members_that_serve_it() {
    let route = route_of(
        &CLASSES,
        r#"{"uri": "/orders/{id:[0-9]+}/{line}", "class": "app.OrderHandler"}"#,
    );
    assert_eq!(route.path.as_deref(), Some("/web/shop/orders/{id}/{line}"));
    assert_eq!(route.uri.as_deref(), Some("/orders/{id:[0-9]+}/{line}"));
    let parameters: Vec<_> = route
        .parameters
        .iter()
        .map(|p| (p.name.as_str(), p.pattern.as_deref()))
        .collect();
    assert_eq!(parameters, [("id", Some("[0-9]+")), ("line", None)]);
    assert_eq!(route.class.as_deref(), Some("app.OrderHandler"));
    assert_eq!(route.service.as_deref(), Some("shop"));
    assert_eq!(route.web_app, None);
    assert_eq!(
        served(&route),
        [
            "DELETE app.BaseHandler.handleDelete",
            "GET app.OrderHandler.HandleGet",
            "POST app.OrderHandler.HandlePost",
        ]
    );
    assert_eq!(route.source.kind, SourceKind::Handlers);
    assert_eq!(route.source.place.file, "shop.handlers");
    assert!(route.complete, "{:?}", route.incomplete);
    assert!(!route.is_disabled);
}

#[test]
fn listed_methods_are_the_operations() {
    let route = route_of(
        &CLASSES,
        r#"{"uri": "/o", "class": "app.OrderHandler", "methods": ["PUT", "GET"], "enabled": false}"#,
    );
    assert_eq!(served(&route), ["GET app.OrderHandler.HandleGet", "PUT -"]);
    assert_eq!(route.operations[1].method, HttpMethod::Put);
    assert!(route.is_disabled);
    assert!(route.complete, "{:?}", route.incomplete);
}

#[test]
fn a_route_says_why_it_is_not_whole() {
    let plain = "class app.Plain:\nend class.\n";
    let own = "class app.Own inherits OpenEdge.Web.WebHandler:
  method override public integer HandleRequest():
    return 0.
  end method.
end class.
";
    let orphan = "class app.Orphan inherits app.Gone:\nend class.\n";
    let classes = [
        ("src/app/Plain.cls", plain),
        ("src/app/Own.cls", own),
        ("src/app/Orphan.cls", orphan),
    ];
    let cases = [
        ("app.Missing", RouteReason::ClassNotFound),
        // The class is found by its file, so the case counts.
        ("app.plain", RouteReason::ClassNotFound),
        ("app.Plain", RouteReason::NotAWebHandler),
        ("app.Own", RouteReason::OwnDispatch),
        ("app.Orphan", RouteReason::SuperclassNotFound),
    ];
    for (class, reason) in cases {
        let route = route_of(&classes, &format!(r#"{{"uri": "/x", "class": "{class}"}}"#));
        assert_eq!(route.class.as_deref(), Some(class));
        assert_eq!(route.incomplete, [reason], "{class}");
        assert!(!route.complete);
    }
}

#[test]
fn what_an_entry_says_and_the_model_does_not_read_is_a_reason() {
    let route = route_of(
        &CLASSES,
        r#"{"uri": "/o/.*", "class": "app.OrderHandler", "methods": ["GET", "LINK"], "roles": []}"#,
    );
    assert_eq!(route.path, None);
    assert_eq!(route.uri.as_deref(), Some("/o/.*"));
    assert_eq!(
        route.incomplete,
        [
            RouteReason::MethodsUnknown,
            RouteReason::UnknownKey,
            RouteReason::UriPattern,
        ]
    );
    assert_eq!(served(&route), ["GET app.OrderHandler.HandleGet"]);
}

#[test]
fn a_chain_that_returns_to_itself_ends() {
    let classes = [
        ("src/app/A.cls", "class app.A inherits app.B:\nend class.\n"),
        ("src/app/B.cls", "class app.B inherits app.A:\nend class.\n"),
    ];
    let route = route_of(&classes, r#"{"uri": "/x", "class": "app.A"}"#);
    assert!(!route.complete);
    assert!(route.operations.is_empty());
}

#[test]
fn a_shipped_superclass_is_followed_to_the_web_handler() {
    let text = "class app.Greeter inherits OpenEdge.Web.DefaultWebHandler:
  method override protected integer HandleGet(input req as OpenEdge.Web.IWebRequest):
    return 0.
  end method.
end class.
";
    let route = route_of(
        &[("src/app/Greeter.cls", text)],
        r#"{"uri": "/x", "class": "app.Greeter"}"#,
    );
    assert!(route.complete, "{:?}", route.incomplete);
    assert!(
        served(&route).contains(&"GET app.Greeter.HandleGet".to_string()),
        "{route:?}"
    );
}

#[test]
fn a_file_of_a_deployment_names_its_web_application_and_service() {
    let text = r#"{"version": "2.0", "handlers": [{"uri": "/o", "class": "app.OrderHandler"}]}"#;
    let model = model(
        &CLASSES,
        &[
            (
                "webapps/store/WEB-INF/adapters/web/shop/shop.handlers",
                text,
            ),
            ("webapps/ROOT/WEB-INF/adapters/web/ROOT/ROOT.handlers", text),
        ],
    );
    let routes: Vec<_> = model
        .routes
        .iter()
        .map(|r| {
            (
                r.path.as_deref(),
                r.web_app.as_deref(),
                r.service.as_deref(),
            )
        })
        .collect();
    assert_eq!(
        routes,
        [
            (Some("/web/o"), Some("ROOT"), None),
            (Some("/web/shop/o"), Some("store"), Some("shop")),
        ]
    );
}

#[test]
fn a_file_that_is_not_read_is_a_problem() {
    let cases = [
        ("{", RouteProblemKind::NotJson),
        (r#"{"handlers": []}"#, RouteProblemKind::UnsupportedVersion),
        (r#"{"version": "2.0"}"#, RouteProblemKind::InvalidEntry),
        (
            r#"{"version": "2.0", "handlers": [], "extra": 1}"#,
            RouteProblemKind::UnknownKey,
        ),
        (
            r#"{"version": "2.0", "handlers": [{"uri": "/x"}]}"#,
            RouteProblemKind::InvalidEntry,
        ),
        (
            r#"{"version": "2.0", "handlers": [{"uri": "/x", "class": "a b"}]}"#,
            RouteProblemKind::InvalidEntry,
        ),
    ];
    for (text, kind) in cases {
        let model = model(&CLASSES, &[("x.handlers", text)]);
        assert!(model.routes.is_empty(), "{text}");
        let problems: Vec<_> = model.route_problems.iter().map(|p| p.kind).collect();
        assert_eq!(problems, [kind], "{text}");
        assert_eq!(model.route_problems[0].place.file, "x.handlers");
    }
}

#[test]
fn a_column_of_a_broken_file_counts_characters() {
    let model = model(&CLASSES, &[("x.handlers", "{\"\u{e9}\u{e9}\u{e9}\": x}")]);
    let place = &model.route_problems[0].place;
    assert_eq!((place.line, place.column), (1, 9));
}

#[test]
fn a_place_is_that_of_its_entry() {
    let text = "{\n \"version\": \"2.0\",\n \"handlers\": [\n  {\"uri\": \"/a\", \"class\": \"app.OrderHandler\"},\n  {\"uri\": \"/b\"}\n ]\n}\n";
    let model = model(&CLASSES, &[("x.handlers", text)]);
    let route = &model.routes[0].source.place;
    let problem = &model.route_problems[0].place;
    assert_eq!((route.line, route.column), (4, 3));
    assert_eq!((problem.line, problem.column), (5, 3));
}

const PROPERTIES: &str = "[AppServer.SessMgr.demo]
password=do-not-copy-1
[demo.store.WEB]
adapterEnabled=1
defaultHandler=OpenEdge.Web.DefaultWebHandler
handler1=app.OrderHandler: /orders/{id}
handler2=app.BaseHandler: /base
handler4=app.OrderHandler: /late
handlerX=do-not-copy-2
secret=do-not-copy-3
[demo.other.WEB]
defaultHandler=${WEB.defaultHandler}
handler1=do not copy 4
";

#[test]
fn the_handler_lines_of_a_web_section_are_routes() {
    let model = model(&CLASSES, &[("openedge.properties", PROPERTIES)]);
    let routes: Vec<_> = model
        .routes
        .iter()
        .map(|r| {
            (
                r.web_app.as_deref().unwrap(),
                r.path.as_deref(),
                r.class.as_deref().unwrap(),
                r.order,
                r.is_default,
                r.incomplete.as_slice(),
            )
        })
        .collect();
    let default = "OpenEdge.Web.DefaultWebHandler";
    let reference = "${WEB.defaultHandler}";
    let none: &[RouteReason] = &[];
    assert_eq!(
        routes,
        [
            (
                "other",
                None,
                reference,
                None,
                true,
                &[RouteReason::ClassReference][..]
            ),
            ("store", None, default, None, true, none),
            (
                "store",
                Some("/web/base"),
                "app.BaseHandler",
                Some(2),
                false,
                none
            ),
            (
                "store",
                Some("/web/late"),
                "app.OrderHandler",
                Some(4),
                false,
                &[RouteReason::HandlerOrder][..]
            ),
            (
                "store",
                Some("/web/orders/{id}"),
                "app.OrderHandler",
                Some(1),
                false,
                none
            ),
        ]
    );
    let problems: Vec<_> = model
        .route_problems
        .iter()
        .map(|p| (p.kind, p.place.line))
        .collect();
    assert_eq!(
        problems,
        [
            (RouteProblemKind::LineNotUnderstood, 9),
            (RouteProblemKind::LineNotUnderstood, 13),
        ]
    );
    assert!(!model.to_json().unwrap().contains("do-not-copy"));
    assert!(!model.to_json().unwrap().contains("do not copy"));
}

#[test]
fn the_order_of_the_route_files_does_not_change_the_model() {
    let text = handlers(r#"{"uri": "/o", "class": "app.OrderHandler"}"#);
    let files = [
        ("b.handlers", text.as_str()),
        ("a.handlers", text.as_str()),
        ("openedge.properties", PROPERTIES),
    ];
    let mut reversed = files;
    reversed.reverse();
    assert_eq!(
        model(&CLASSES, &files).to_json().unwrap(),
        model(&CLASSES, &reversed).to_json().unwrap()
    );
}

const GREETER: &str = "class app.api.GreetingHandler:
end class.
";

/// Each route of a convention as `path target [VERB ...] reasons`.
fn matched(model: &ApiModel) -> Vec<String> {
    model
        .routes
        .iter()
        .map(|r| {
            assert_eq!(r.source.kind, SourceKind::Convention);
            let target = r.class.as_deref().or(r.program.as_deref());
            let target = target.unwrap_or_else(|| panic!("no target: {r:?}"));
            let path = r.path.as_deref().unwrap_or("-");
            format!("{path} {target} {:?} {:?}", served(r), r.incomplete)
        })
        .collect()
}

#[test]
fn a_class_convention_gives_a_route_for_each_class_that_matches() {
    let abstract_class = "class app.api.BaseHandler abstract:\nend class.\n";
    let classes = [
        ("src/app/api/GreetingHandler.cls", GREETER),
        ("src/app/api/BaseHandler.cls", abstract_class),
        (
            "src/app/api/sub/DeepHandler.cls",
            "class app.api.sub.DeepHandler:\nend class.\n",
        ),
        ("src/app/OrderHandler.cls", ORDERS),
        ("src/app/BaseHandler.cls", BASE),
    ];
    let conventions = "[[routes.convention]]
class = \"APP.API.{name}handler\"
uri = \"/api/{name}/{id}\"
methods = [\"POST\"]
[[routes.convention]]
class = \"app.{name}Handler\"
uri = \"/direct/{name}\"
";
    let model = model_with(&classes, &[], conventions);
    assert_eq!(
        matched(&model),
        [
            r#"/web/api/Greeting/{id} app.api.GreetingHandler ["POST -"] []"#,
            r#"/web/direct/Base app.BaseHandler ["DELETE app.BaseHandler.handleDelete"] []"#,
            r#"/web/direct/Order app.OrderHandler ["DELETE app.BaseHandler.handleDelete", "GET app.OrderHandler.HandleGet", "POST app.OrderHandler.HandlePost"] []"#,
        ]
    );
    let place = &model.routes[0].source.place;
    assert_eq!(place.file, "src/app/api/GreetingHandler.cls");
}

#[test]
fn a_class_with_no_methods_to_go_by_says_so() {
    let lost = "class app.api.LostHandler inherits app.Gone:\nend class.\n";
    let classes = [
        ("src/app/api/GreetingHandler.cls", GREETER),
        ("src/app/api/LostHandler.cls", lost),
    ];
    let convention = "[[routes.convention]]
class = \"app.api.{name}Handler\"
uri = \"/{name}\"
";
    assert_eq!(
        matched(&model_with(&classes, &[], convention)),
        [
            r#"/web/Greeting app.api.GreetingHandler [] [MethodsUnknown]"#,
            r#"/web/Lost app.api.LostHandler [] [MethodsUnknown, SuperclassNotFound]"#,
        ]
    );
}

#[test]
fn a_program_convention_matches_the_names_that_run_finds() {
    let classes = [
        ("src/web/orders/list.p", "message 1.\n"),
        ("src/web/ping.w", "message 1.\n"),
        ("src/web/ping.p", "message 1.\n"),
        ("src/other/skip.p", "message 1.\n"),
        ("src/web/part.i", "message 1.\n"),
    ];
    let conventions = "[[routes.convention]]
program = \"web/{path}.p\"
uri = \"/cgi/{path}\"
methods = [\"POST\", \"GET\", \"POST\"]
[[routes.convention]]
program = \"web/{path}.w\"
uri = \"/win/{path}\"
";
    assert_eq!(
        matched(&model_with(&classes, &[], conventions)),
        [
            r#"/web/cgi/orders/list src/web/orders/list.p ["GET -", "POST -"] []"#,
            r#"/web/cgi/ping src/web/ping.p ["GET -", "POST -"] []"#,
            r#"/web/win/ping src/web/ping.w [] [MethodsUnknown]"#,
        ]
    );
}

#[test]
fn a_route_that_a_file_lists_and_a_convention_matches_is_there_twice() {
    let text = handlers(r#"{"uri": "/direct/Order", "class": "app.OrderHandler"}"#);
    let convention = "[[routes.convention]]
class = \"app.{name}Handler\"
uri = \"/shop/direct/{name}\"
";
    let model = model_with(&CLASSES, &[("shop.handlers", &text)], convention);
    let kinds: Vec<_> = model
        .routes
        .iter()
        .filter(|r| r.class.as_deref() == Some("app.OrderHandler"))
        .map(|r| (r.path.as_deref().unwrap(), r.source.kind))
        .collect();
    assert_eq!(
        kinds,
        [
            ("/web/shop/direct/Order", SourceKind::Handlers),
            ("/web/shop/direct/Order", SourceKind::Convention),
        ]
    );
}

#[test]
fn a_file_is_read_up_to_its_limits() {
    let entry = r#"{"uri": "/a", "class": "app.OrderHandler"}"#;
    let text = handlers(&vec![entry; 4097].join(",\n"));
    let listed = model(&CLASSES, &[("shop.handlers", &text)]);
    let problems: Vec<_> = listed.route_problems.iter().map(|p| p.kind).collect();
    assert_eq!(problems, [RouteProblemKind::TooMany]);
    assert_eq!(listed.routes.len(), 4096);

    let long = format!("/{}", "a".repeat(1024));
    let route = route_of(
        &CLASSES,
        &format!(r#"{{"uri": "{long}", "class": "app.OrderHandler"}}"#),
    );
    assert_eq!(route.path, None);
    assert_eq!(route.incomplete, [RouteReason::UriPattern]);
}
