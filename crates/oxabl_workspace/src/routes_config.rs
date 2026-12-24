//! The `[routes]` table of `oxabl.toml`: where the API model finds the HTTP routes of a
//! project (`docs/design/api-model.md`, "Routes").

use std::path::PathBuf;

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// The `[routes]` table. Every path is relative to the directory of `oxabl.toml`.
///
/// With no `handlers` and no `instances`, the `.handlers` files are those that the walk of the
/// workspace finds, so the excludes of `[workspace.sources]` hold.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize, JsonSchema)]
#[serde(default, deny_unknown_fields)]
pub struct RoutesConfig {
    /// Directories that hold `<service>.handlers` files, at any depth.
    pub handlers: Vec<PathBuf>,

    /// Directories of PASOE instances. Their `.handlers` files are read from
    /// `webapps/<app>/WEB-INF/adapters/web/<service>/`.
    pub instances: Vec<PathBuf>,

    /// `openedge.properties` files, for the `handlerN=` and `defaultHandler=` lines of
    /// `[<instance>.<app>.WEB]`. A file is read only when it is named here, because it can hold
    /// passwords, and no value of another key reaches the model or a message.
    pub properties: Vec<PathBuf>,

    /// Routes that the code follows by a convention and that no file lists.
    #[schemars(with = "Vec<ConventionText>")]
    pub convention: Vec<RouteConvention>,
}

/// An HTTP method that a WebHandler can serve.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Deserialize, Serialize, JsonSchema,
)]
#[serde(rename_all = "UPPERCASE")]
pub enum HttpMethod {
    Delete,
    Get,
    Head,
    Options,
    Patch,
    Post,
    Put,
    Trace,
}

impl HttpMethod {
    /// Every method, sorted.
    pub const ALL: [HttpMethod; 8] = [
        Self::Delete,
        Self::Get,
        Self::Head,
        Self::Options,
        Self::Patch,
        Self::Post,
        Self::Put,
        Self::Trace,
    ];

    /// The method of `OpenEdge.Web.WebHandler` that serves it.
    pub fn handler(self) -> &'static str {
        match self {
            Self::Delete => "HandleDelete",
            Self::Get => "HandleGet",
            Self::Head => "HandleHead",
            Self::Options => "HandleOptions",
            Self::Patch => "HandlePatch",
            Self::Post => "HandlePost",
            Self::Put => "HandlePut",
            Self::Trace => "HandleTrace",
        }
    }

    /// The method that `name` spells, in upper case.
    pub fn named(name: &str) -> Option<Self> {
        Self::ALL
            .into_iter()
            .find(|method| method.handler()[6..].eq_ignore_ascii_case(name))
            .filter(|_| !name.bytes().any(|b| b.is_ascii_lowercase()))
    }
}

/// What a convention matches.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConventionKind {
    /// Classes, by their full name.
    Class,
    /// Procedure files, by their path on the PROPATH with `/`.
    Program,
}

/// One `[[routes.convention]]` as the file writes it.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
struct ConventionText {
    /// A class name with one `{capture}`, for example `app.api.{name}Handler`. The capture holds
    /// no `.`. Give `class` or `program`.
    class: Option<String>,
    /// A procedure path on the PROPATH with one `{capture}`, for example `web/{path}.p`. The
    /// capture can hold `/`.
    program: Option<String>,
    /// The URI template of each match, below `/web`, for example `/api/{name}`. It holds the
    /// capture of the pattern once, which the matched text replaces. Other `{names}` stay path
    /// parameters.
    uri: String,
    /// The HTTP methods of the routes. Without it, those whose `Handle<Verb>` method the class
    /// overrides.
    #[serde(default)]
    methods: Vec<HttpMethod>,
}

/// A checked `[[routes.convention]]`.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(try_from = "ConventionText")]
pub struct RouteConvention {
    kind: ConventionKind,
    /// The literal text before and after the capture of the pattern.
    before: String,
    after: String,
    /// The URI template before and after the capture.
    uri_before: String,
    uri_after: String,
    methods: Vec<HttpMethod>,
}

impl RouteConvention {
    pub fn kind(&self) -> ConventionKind {
        self.kind
    }

    /// The methods that the table states, sorted and each once.
    pub fn methods(&self) -> &[HttpMethod] {
        &self.methods
    }

    /// The pattern as the table writes it, with `*` for the capture.
    pub fn shown(&self) -> String {
        format!("{}*{}", self.before, self.after)
    }

    /// The text that the capture takes from `name`, when `name` matches. ABL names do not differ
    /// by case.
    pub fn capture<'a>(&self, name: &'a str) -> Option<&'a str> {
        let end = name.len().checked_sub(self.after.len())?;
        let start = self.before.len();
        let captured = name.get(start..end)?;
        let matches = name.get(..start)?.eq_ignore_ascii_case(&self.before)
            && name.get(end..)?.eq_ignore_ascii_case(&self.after);
        let whole = !captured.is_empty()
            && (self.kind == ConventionKind::Program || !captured.contains('.'));
        (matches && whole).then_some(captured)
    }

    /// The URI template of the match that captured `captured`.
    pub fn uri(&self, captured: &str) -> String {
        format!("{}{captured}{}", self.uri_before, self.uri_after)
    }
}

impl TryFrom<ConventionText> for RouteConvention {
    type Error = String;

    fn try_from(text: ConventionText) -> Result<Self, String> {
        let (kind, pattern) = match (text.class, text.program) {
            (Some(class), None) => (ConventionKind::Class, class),
            (None, Some(program)) => (ConventionKind::Program, program),
            _ => return Err("a route convention needs `class` or `program`, one of them".into()),
        };
        let (before, capture, after) = split_pattern(&pattern)?;
        let placeholder = format!("{{{capture}}}");
        let mut uri_parts = text.uri.split(&placeholder);
        let (Some(uri_before), Some(uri_after), None) =
            (uri_parts.next(), uri_parts.next(), uri_parts.next())
        else {
            return Err(format!(
                "`uri = \"{}\"` must hold `{placeholder}` of its pattern once",
                text.uri
            ));
        };
        if !uri_before.starts_with('/') {
            return Err(format!("`uri = \"{}\"` must start with `/`", text.uri));
        }
        let mut methods = text.methods;
        methods.sort_unstable();
        methods.dedup();
        Ok(Self {
            kind,
            before: before.to_string(),
            after: after.to_string(),
            uri_before: uri_before.to_string(),
            uri_after: uri_after.to_string(),
            methods,
        })
    }
}

/// The text before the capture, its name and the text after it.
fn split_pattern(pattern: &str) -> Result<(&str, &str, &str), String> {
    let refused = || {
        format!(
            "the pattern `{pattern}` is not understood: it is literal text with one `{{name}}`, \
             and has no `*`, `?`, `[` or `\\`"
        )
    };
    let (before, rest) = pattern.split_once('{').ok_or_else(refused)?;
    let (capture, after) = rest.split_once('}').ok_or_else(refused)?;
    let is_literal =
        |text: &str| !text.contains(['{', '}', '*', '?', '[', ']', '\\']) && !text.contains(' ');
    let is_named = !capture.is_empty()
        && capture
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'_');
    if !is_named || !is_literal(before) || !is_literal(after) {
        return Err(refused());
    }
    Ok((before, capture, after))
}
