//! A URI template: literal text with `{name}` and `{name:pattern}` parameters.

use crate::model::PathParameter;

/// The longest URI that is read, in bytes.
pub(crate) const URI_BYTES_MAX: usize = 1024;

/// The path of a template with the patterns removed, and its parameters.
#[derive(Debug, PartialEq, Eq)]
pub(crate) struct Template {
    pub path: String,
    pub parameters: Vec<PathParameter>,
}

/// The template of `uri`, or none when `uri` holds what the model does not understand: a regular
/// expression outside a parameter, braces that do not pair, a name that is empty or repeated.
pub(crate) fn template(uri: &str) -> Option<Template> {
    if !uri.starts_with('/') || uri.len() > URI_BYTES_MAX {
        return None;
    }
    let mut path = String::with_capacity(uri.len());
    let mut parameters: Vec<PathParameter> = Vec::new();
    let mut rest = uri;
    while let Some(at) = rest.find('{') {
        literal(&mut path, &rest[..at])?;
        let end = closing_brace(&rest[at..])?;
        let inner = &rest[at + 1..at + end];
        let parameter = parameter(inner)?;
        if parameters.iter().any(|p| p.name == parameter.name) {
            return None;
        }
        path.push('{');
        path.push_str(&parameter.name);
        path.push('}');
        parameters.push(parameter);
        rest = &rest[at + end + 1..];
    }
    literal(&mut path, rest)?;
    Some(Template { path, parameters })
}

fn literal(path: &mut String, text: &str) -> Option<()> {
    let is_plain = !text
        .chars()
        .any(|c| c.is_whitespace() || c.is_control() || "*?+()[]|^$\\{}#".contains(c));
    is_plain.then(|| path.push_str(text))
}

/// The place of the brace that closes the one at the start of `text`. A pattern can hold braces
/// of its own, such as `{id:[0-9]{3}}`.
fn closing_brace(text: &str) -> Option<usize> {
    let mut depth = 0_u32;
    for (at, byte) in text.bytes().enumerate() {
        match byte {
            b'{' => depth = depth.checked_add(1)?,
            b'}' => {
                depth = depth.checked_sub(1)?;
                if depth == 0 {
                    return Some(at);
                }
            }
            _ => {}
        }
    }
    None
}

fn parameter(inner: &str) -> Option<PathParameter> {
    let (name, pattern) = match inner.split_once(':') {
        Some((name, pattern)) => (name, Some(pattern)),
        None => (inner, None),
    };
    let is_name = !name.is_empty()
        && name
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '-');
    if !is_name || pattern.is_some_and(str::is_empty) {
        return None;
    }
    Some(PathParameter {
        name: name.to_string(),
        pattern: pattern.map(str::to_string),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parameters_leave_the_path_with_their_names() {
        let read = template("/a/{id:[0-9]{3}}/b.json/{line-no}").unwrap();
        assert_eq!(read.path, "/a/{id}/b.json/{line-no}");
        assert_eq!(read.parameters[0].pattern.as_deref(), Some("[0-9]{3}"));
        assert_eq!(read.parameters[1].name, "line-no");
        assert_eq!(read.parameters[1].pattern, None);
    }

    #[test]
    fn what_is_not_understood_is_no_template() {
        for uri in [
            "a", "", "/a.*", "/a|b", "/a/{}", "/a/{x", "/a/x}", "/{a}/{a}", "/{a:}", "/a b",
            "/{a b}", "/(a)",
        ] {
            assert_eq!(template(uri), None, "{uri}");
        }
    }
}
