//! One child of a scope or of an expandable value, as the adapter keeps it between the question
//! to the AVM and the answer to the editor.

use oxabl_debug::{
    Access, ArrayItem, ClassMember, Field, MemberKind, Parameter, ParameterMode, Reply, Value,
    Variable, Visibility,
};
use serde_json::{Value as Json, json};

use super::EXPRESSION_CHARS_MAX;
use super::Handles;
use super::format::{array_len, cut, display, is_primitive, object_class};

/// The type of the items of an array.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Element {
    Scalar(String),
    Object(String),
}

impl Element {
    #[must_use]
    pub fn name(&self) -> &str {
        match self {
            Element::Scalar(name) | Element::Object(name) => name,
        }
    }
}

/// What a value expands to. The children are asked from the AVM when the editor opens it, and
/// never before.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expand {
    None,
    /// The fields of the current record of a buffer or temp-table (`GET-FIELDS`).
    Buffer(String),
    /// The attributes of a dataset that the AVM can read.
    Dataset(String),
    /// The items of an array (`GET-ARRAY`).
    Array {
        expr: String,
        element: Element,
        extent: usize,
    },
    /// The members that one class of an object declares (`GET-CLASS-INFO`), and the next base
    /// class one level deeper.
    Object {
        expr: String,
        depth: u32,
    },
}

#[derive(Debug, Clone)]
pub struct Item {
    pub name: String,
    /// The expression that names the value to the AVM, for `evaluateName`. Empty for none.
    pub expr: String,
    pub type_text: String,
    pub value: String,
    pub expand: Expand,
    pub read_only: bool,
    pub kind: &'static str,
    pub visibility: Option<Visibility>,
}

impl Item {
    fn base(name: &str, expr: String, type_text: String, value: &Value) -> Item {
        Item {
            name: name.to_string(),
            expr,
            type_text,
            value: display(value),
            expand: Expand::None,
            read_only: false,
            kind: "data",
            visibility: None,
        }
    }

    /// A value of a declared type: a scalar, an array (`extent` or an array value) or an object.
    /// `class` is the class that the AVM names for an object, when it does.
    #[must_use]
    pub fn typed(
        name: &str,
        expr: String,
        declared: &str,
        class: Option<String>,
        value: &Value,
    ) -> Item {
        let element = match (&class, is_primitive(declared)) {
            (Some(class), _) => Element::Object(class.clone()),
            (None, true) => Element::Scalar(declared.to_string()),
            (None, false) => Element::Object(declared.to_string()),
        };
        let mut item = Item::base(name, expr.clone(), element.name().to_string(), value);
        if let Some(extent) = array_len(value) {
            item.type_text = format!("{}[{extent}]", element.name());
            if extent > 0 {
                item.expand = Expand::Array {
                    expr,
                    element,
                    extent,
                };
            }
        } else if let Some(runtime) = object_class(value) {
            if class.is_none() {
                item.type_text = runtime;
            }
            item.expand = Expand::Object { expr, depth: 0 };
        }
        item
    }

    #[must_use]
    pub fn from_variable(variable: &Variable, prefix: &str) -> Item {
        let expr = format!("{prefix}{}", variable.name);
        let mut item = Item::typed(
            &variable.name,
            expr,
            &variable.type_name,
            variable.class.clone(),
            &variable.value,
        );
        item.read_only = variable.access == Access::ReadOnly;
        item.kind = match variable.kind {
            MemberKind::Property => "property",
            MemberKind::Variable => "data",
        };
        item
    }

    #[must_use]
    pub fn from_parameter(parameter: &Parameter) -> Item {
        let mode = match &parameter.mode {
            ParameterMode::Input => "INPUT",
            ParameterMode::Output => "OUTPUT",
            ParameterMode::InputOutput => "INPUT-OUTPUT",
            ParameterMode::Other(mode) => mode.as_str(),
        };
        let mut item = Item::typed(
            &parameter.name,
            parameter.name.clone(),
            &parameter.type_name,
            None,
            &parameter.value,
        );
        if let ParameterMode::Other(mode) = &parameter.mode {
            item.type_text = mode.clone();
            item.expand = table_like(mode, &parameter.name);
        } else {
            item.type_text = format!("{mode} {}", item.type_text);
        }
        item.read_only = parameter.access == Access::ReadOnly;
        item
    }

    #[must_use]
    pub fn from_field(field: &Field, buffer: &str) -> Item {
        // A field with an extent has the value `[n]`, and `GET-ARRAY buffer.field` gives its items.
        let mut item = Item::typed(
            &field.name,
            format!("{buffer}.{}", field.name),
            &field.type_name,
            None,
            &field.value,
        );
        item.read_only = field.access == Access::ReadOnly;
        item
    }

    #[must_use]
    pub fn from_member(member: &ClassMember, parent: &str) -> Item {
        let expr = format!("{parent}:{}", member.name);
        let mut item = Item::typed(&member.name, expr, &member.type_name, None, &member.value);
        item.read_only = member.access == Access::ReadOnly;
        item.kind = match member.kind {
            MemberKind::Property => "property",
            MemberKind::Variable => "data",
        };
        item.visibility = Some(member.visibility);
        item
    }

    /// The item of an array, `[1]` for the first.
    #[must_use]
    pub fn from_array_item(item: &ArrayItem, array: &str, element: &Element) -> Item {
        let expr = format!("{array}[{}]", item.index);
        let name = format!("[{}]", item.index);
        match element {
            Element::Scalar(ty) => Item::typed(&name, expr, ty, None, &item.value),
            Element::Object(class) => {
                Item::typed(&name, expr, class, Some(class.clone()), &item.value)
            }
        }
    }

    /// The base class of an object, one level deeper than the members that came before it.
    #[must_use]
    pub fn base_class(class: &str, expr: &str, depth: u32) -> Item {
        let mut item = Item::base(
            "<base>",
            String::new(),
            class.to_string(),
            &Value::Bare(class.to_string()),
        );
        item.kind = "baseClass";
        item.expand = Expand::Object {
            expr: expr.to_string(),
            depth: depth.saturating_add(1),
        };
        item
    }

    /// An entry of a list of buffers, temp-tables or datasets.
    #[must_use]
    pub fn named(name: &str, what: &str, expand: Expand) -> Item {
        let mut item = Item::base(name, String::new(), what.to_string(), &Value::Unknown);
        item.value = what.to_string();
        item.expand = expand;
        item
    }

    // The longest text that a question about this item would send to the AVM.
    fn expand_chars(&self) -> usize {
        let chars = |text: &str| text.chars().count();
        match &self.expand {
            Expand::None => 0,
            Expand::Buffer(name) | Expand::Dataset(name) => chars(name),
            Expand::Array { expr, .. } | Expand::Object { expr, .. } => chars(expr),
        }
    }

    /// The JSON of a `variables` response. An item that expands gets a reference in `handles`,
    /// unless the table is full or a name is too long to send: then it shows with reference 0
    /// and cannot be opened. Every text that the AVM gave is cut at the bound of a value, and an
    /// expression longer than `evaluate` takes is not offered as `evaluateName`.
    pub fn to_json(&self, handles: &mut Handles, frame: usize) -> Json {
        let reference = match self.expand {
            Expand::None => 0,
            _ if self.expand_chars() > EXPRESSION_CHARS_MAX => 0,
            _ => handles.lazy(frame, self.expand.clone()),
        };
        let mut hint = json!({"kind": self.kind});
        if self.read_only {
            hint["attributes"] = json!(["readOnly"]);
        }
        if let Some(visibility) = self.visibility {
            hint["visibility"] = json!(match visibility {
                Visibility::Public => "public",
                Visibility::Protected => "protected",
                Visibility::Private => "private",
            });
        }
        let mut out = json!({
            "name": cut(&self.name),
            "value": cut(&self.value),
            "type": cut(&self.type_text),
            "variablesReference": reference,
            "presentationHint": hint,
        });
        if !self.expr.is_empty() && self.expr.chars().count() <= EXPRESSION_CHARS_MAX {
            out["evaluateName"] = json!(self.expr);
        }
        if let Expand::Array { extent, .. } = &self.expand {
            out["indexedVariables"] = json!(extent);
        }
        out
    }
}

/// The items that the reply to a question makes, as the `variables` request shows them. The
/// fuzz target `reply` and the robustness test feed it every frame that parses, to show that no
/// reply of the AVM breaks the view of it.
#[must_use]
pub fn items_of_reply(reply: &Reply) -> Vec<Item> {
    match reply {
        Reply::Variables(rows) => rows
            .iter()
            .map(|row| Item::from_variable(row, ""))
            .collect(),
        Reply::Parameters(rows) => rows.iter().map(Item::from_parameter).collect(),
        Reply::Fields { buffer, fields } => fields
            .iter()
            .map(|field| Item::from_field(field, buffer))
            .collect(),
        Reply::ClassInfo(info) => {
            let mut items: Vec<Item> = info
                .members
                .iter()
                .map(|member| Item::from_member(member, &info.expression))
                .collect();
            if let Some(base) = &info.base {
                items.push(Item::base_class(base, &info.expression, info.depth));
            }
            items
        }
        Reply::Array { name, items } => {
            let element = Element::Scalar("UNKNOWN".to_string());
            items
                .iter()
                .map(|item| Item::from_array_item(item, name, &element))
                .collect()
        }
        Reply::Watchpoints(rows) => rows
            .iter()
            .map(|row| {
                Item::typed(
                    &row.expression,
                    row.expression.clone(),
                    &row.type_name,
                    None,
                    &row.value,
                )
            })
            .collect(),
        _ => Vec::new(),
    }
}

// What the AVM calls a parameter that is a table, a dataset or a buffer.
fn table_like(mode: &str, name: &str) -> Expand {
    let upper = mode.to_ascii_uppercase();
    if upper.ends_with("TABLE-HANDLE") || upper.ends_with("DATASET-HANDLE") {
        return Expand::None;
    }
    if upper.ends_with("DATASET") {
        return Expand::Dataset(name.to_string());
    }
    if upper.ends_with("TABLE") || upper == "BUFFER" {
        return Expand::Buffer(name.to_string());
    }
    Expand::None
}

#[cfg(test)]
mod tests {
    use super::*;

    fn var(name: &str, ty: &str, class: Option<&str>, extent: i32, value: Value) -> Variable {
        Variable {
            name: name.into(),
            type_name: ty.into(),
            class: class.map(str::to_string),
            kind: MemberKind::Variable,
            extent,
            access: Access::ReadWrite,
            value,
        }
    }

    #[test]
    fn a_scalar_does_not_expand() {
        let item = Item::from_variable(
            &var("iCount", "INTEGER", None, 0, Value::Bare("1".into())),
            "",
        );
        assert_eq!(item.expand, Expand::None);
        assert_eq!(item.type_text, "INTEGER");
        assert_eq!(item.value, "1");
    }

    #[test]
    fn an_array_expands_to_its_items_with_their_element_type() {
        let item = Item::from_variable(
            &var("aInt", "INTEGER", None, 3, Value::Bare("[3]".into())),
            "",
        );
        assert_eq!(item.type_text, "INTEGER[3]");
        assert_eq!(
            item.expand,
            Expand::Array {
                expr: "aInt".into(),
                element: Element::Scalar("INTEGER".into()),
                extent: 3
            }
        );
        let objects = Item::from_variable(
            &var(
                "aObj",
                "Progress.Lang.Object",
                Some("Base"),
                2,
                Value::Bare("[2]".into()),
            ),
            "THIS-OBJECT:",
        );
        assert_eq!(objects.expr, "THIS-OBJECT:aObj");
        assert_eq!(objects.type_text, "Base[2]");
    }

    #[test]
    fn an_empty_array_and_an_unset_object_have_nothing_to_open() {
        let empty = Item::from_variable(
            &var("aNone", "INTEGER", None, -32767, Value::Bare("[0]".into())),
            "",
        );
        assert_eq!(empty.expand, Expand::None);
        let unset = Item::from_variable(
            &var(
                "oNone",
                "Progress.Lang.Object",
                Some("Child"),
                0,
                Value::Unknown,
            ),
            "",
        );
        assert_eq!(unset.expand, Expand::None);
        assert_eq!(unset.type_text, "Child");
    }

    #[test]
    fn an_object_expands_and_shows_its_declared_class() {
        let item = Item::from_variable(
            &var(
                "oKid",
                "Progress.Lang.Object",
                Some("Child"),
                0,
                Value::Bare("1002  (Class Child)".into()),
            ),
            "",
        );
        assert_eq!(item.type_text, "Child");
        assert_eq!(item.value, "Child (id 1002)");
        assert_eq!(
            item.expand,
            Expand::Object {
                expr: "oKid".into(),
                depth: 0
            }
        );
    }

    #[test]
    fn a_parameter_shows_its_mode_and_a_table_parameter_opens_as_a_buffer() {
        let input = Parameter {
            mode: ParameterMode::Input,
            name: "ipName".into(),
            type_name: "CHARACTER".into(),
            extent: 0,
            access: Access::ReadWrite,
            value: Value::Text("abc".into()),
        };
        assert_eq!(Item::from_parameter(&input).type_text, "INPUT CHARACTER");
        let table = Parameter {
            mode: ParameterMode::Other("INPUT TABLE".into()),
            name: "ttLine".into(),
            type_name: "UNKNOWN".into(),
            extent: 0,
            access: Access::ReadOnly,
            value: Value::Bare("...".into()),
        };
        let item = Item::from_parameter(&table);
        assert_eq!(item.expand, Expand::Buffer("ttLine".into()));
        assert!(item.read_only);
        let handle = Parameter {
            mode: ParameterMode::Other("INPUT-OUTPUT TABLE-HANDLE".into()),
            name: "hTT".into(),
            ..table
        };
        assert_eq!(Item::from_parameter(&handle).expand, Expand::None);
    }

    #[test]
    fn a_field_with_an_extent_opens_as_an_array_of_its_type() {
        let field = Field {
            name: "_Fil-misc1".into(),
            type_name: "INTEGER".into(),
            access: Access::ReadOnly,
            value: Value::Bare("[8]".into()),
        };
        let item = Item::from_field(&field, "bFile");
        assert_eq!(item.type_text, "INTEGER[8]");
        assert_eq!(
            item.expand,
            Expand::Array {
                expr: "bFile._Fil-misc1".into(),
                element: Element::Scalar("INTEGER".into()),
                extent: 8
            }
        );
        let plain = Field {
            value: Value::Bare("12368".into()),
            access: Access::ReadWrite,
            ..field
        };
        assert_eq!(Item::from_field(&plain, "bFile").expand, Expand::None);
    }

    #[test]
    fn a_member_of_an_object_names_its_path() {
        let member = ClassMember {
            kind: MemberKind::Property,
            name: "Inner".into(),
            type_name: "HolderBase".into(),
            visibility: Visibility::Private,
            access: Access::ReadOnly,
            value: Value::Bare("1003  (Class HolderBase)".into()),
        };
        let item = Item::from_member(&member, "oHolder");
        assert_eq!(item.expr, "oHolder:Inner");
        assert_eq!(item.kind, "property");
        assert_eq!(item.visibility, Some(Visibility::Private));
        assert_eq!(
            item.expand,
            Expand::Object {
                expr: "oHolder:Inner".into(),
                depth: 0
            }
        );
    }

    #[test]
    fn every_text_that_the_avm_gave_is_cut_in_the_json() {
        let long = "n".repeat(5000);
        let member = ClassMember {
            kind: MemberKind::Variable,
            name: long.clone(),
            type_name: "T".repeat(5000),
            visibility: Visibility::Public,
            access: Access::ReadWrite,
            value: Value::Bare(format!("1002  (Class {})", "C".repeat(5000))),
        };
        let item = Item::from_member(&member, "oHolder");
        let mut handles = Handles::default();
        let json = item.to_json(&mut handles, 0);
        for key in ["name", "value", "type"] {
            let text = json[key].as_str().unwrap_or("");
            assert_eq!(text.chars().count(), 1000 + 1, "{key}");
        }
        // The name is too long to send back to the AVM: no evaluate name, and the value does not
        // open.
        assert!(json.get("evaluateName").is_none());
        assert_eq!(json["variablesReference"], 0);
        assert!(handles.is_empty());
        let plain = Item::named("error", &long, Expand::None).to_json(&mut handles, 0);
        assert_eq!(
            plain["value"].as_str().map(|v| v.chars().count()),
            Some(1001)
        );
    }
}
