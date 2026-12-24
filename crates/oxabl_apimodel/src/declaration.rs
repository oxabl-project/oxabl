//! The parts that declarations of every kind share: types, extents,
//! parameters, annotations, and the header of a statement with its reasons.

use std::collections::BTreeSet;

use oxabl_ast::{
    AccessModifier, AstPools, DataType, HandleParamKind, NodeId, ParameterDirection,
    ParameterExtent, ParameterType, Span, Statement, StatementKind, StmtList, TypeArguments,
    TypeSource, associate_annotations,
};
use oxabl_lexer::Kind;
use rustc_hash::FxHashMap;

use crate::comment::Comments;
use crate::model::{
    Access, Annotation, Attribute, Extent, Mode, Parameter, ParameterForm, Reason, TypeRef,
};
use crate::view::View;

/// The annotations before each statement of a list.
pub(crate) type Annotations<'a> = FxHashMap<NodeId, Vec<&'a oxabl_ast::Annotation>>;

#[derive(Clone, Copy)]
pub(crate) struct Tree<'a> {
    pub view: &'a View,
    pub pools: &'a AstPools,
}

impl<'a> Tree<'a> {
    pub fn new(view: &'a View) -> Self {
        Tree {
            view,
            pools: &view.program.pools,
        }
    }

    pub fn comments(&self) -> Comments<'a> {
        Comments::of(self.view)
    }

    /// The annotations of each statement of `list` that has some.
    pub fn annotations_of(&self, list: StmtList) -> Annotations<'a> {
        associate_annotations(&self.pools.stmts, list)
            .into_iter()
            .inspect(|_| crate::step())
            .filter_map(|a| Some((a.target?.id, a.annotations)))
            .collect()
    }

    pub fn name(&self, id: oxabl_ast::Identifier) -> String {
        self.pools.ident(id).to_string()
    }

    pub fn text(&self, span: Span) -> &'a str {
        &self.view.text[span.start as usize..span.end as usize]
    }

    /// The header of `stmt`: from its start to the `:` or `.` that follows the
    /// offset `after` outside parentheses, or to its end.
    pub fn header(&self, stmt: &Statement, after: u32) -> Span {
        let mut depth = 0u32;
        let rest = Span {
            start: after,
            end: stmt.span.end,
        };
        let end = self.view.tokens_in(rest).find(|t| {
            match t.kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => depth = depth.saturating_sub(1),
                // In `acme.Name` the period ends nothing.
                Kind::Colon | Kind::Period => {
                    let next = self.view.text[t.end as usize..].chars().next();
                    return depth == 0 && !next.is_some_and(|c| c.is_alphanumeric() || c == '_');
                }
                _ => {}
            }
            false
        });
        Span {
            start: stmt.span.start,
            end: end.map_or(stmt.span.end, |t| t.end),
        }
    }

    pub fn has_word(&self, span: Span, kind: Kind) -> bool {
        self.view.tokens_in(span).any(|t| t.kind == kind)
    }

    /// Why the declaration in `header` is not whole.
    pub fn reasons(&self, header: Span) -> BTreeSet<Reason> {
        let mut reasons = BTreeSet::new();
        let (include, defined, undefined) = self.view.elided_in(header);
        if include {
            reasons.insert(Reason::IncludeNotRead);
        }
        if defined || self.view.can_differ(header) {
            reasons.insert(Reason::PreprocessorReference);
        }
        if undefined {
            reasons.insert(Reason::UndefinedReference);
        }
        if self.view.has_condition(header) {
            reasons.insert(Reason::ConditionalMember);
        }
        reasons
    }

    /// The type of a declaration; `None` when the declaration does not give
    /// one.
    pub fn data_type(&self, ty: &DataType) -> Option<TypeRef> {
        let data_type = |name: &str| TypeRef {
            data_type: Some(name.to_string()),
            ..TypeRef::default()
        };
        let class = |name: String| TypeRef {
            class: Some(name),
            ..TypeRef::default()
        };
        Some(match ty {
            DataType::Integer => data_type("INTEGER"),
            DataType::Int64 => data_type("INT64"),
            DataType::Decimal => data_type("DECIMAL"),
            DataType::Character => data_type("CHARACTER"),
            DataType::Logical => data_type("LOGICAL"),
            DataType::Date => data_type("DATE"),
            DataType::DateTime => data_type("DATETIME"),
            DataType::DateTimeTz => data_type("DATETIME-TZ"),
            DataType::Handle => data_type("HANDLE"),
            DataType::Rowid => data_type("ROWID"),
            DataType::Recid => data_type("RECID"),
            DataType::Raw => data_type("RAW"),
            DataType::Memptr => data_type("MEMPTR"),
            DataType::Longchar => data_type("LONGCHAR"),
            DataType::Clob => data_type("CLOB"),
            DataType::Blob => data_type("BLOB"),
            DataType::Com => data_type("COM-HANDLE"),
            DataType::Class(name) => class(name.clone()),
            DataType::Generic(generic) => class(format!(
                "{}{}",
                generic.class,
                self.type_arguments(&generic.arguments)
            )),
            DataType::PreprocIf(_) => return None,
        })
    }

    /// Recursion is bounded by the nesting limit of the parser.
    fn type_arguments(&self, arguments: &TypeArguments) -> String {
        if arguments.0.is_empty() {
            return String::new();
        }
        let list: Vec<String> = arguments
            .0
            .iter()
            .map(|a| self.name(a.name) + &self.type_arguments(&a.arguments))
            .collect();
        format!("<{}>", list.join(", "))
    }

    pub fn type_source(&self, source: &TypeSource) -> Option<TypeRef> {
        match source {
            TypeSource::Explicit(ty) => self.data_type(ty),
            TypeSource::Like { source } => Some(TypeRef {
                like: Some(self.name(*source)),
                ..TypeRef::default()
            }),
        }
    }

    /// The `EXTENT` of a declaration whose size the tree holds as `size`.
    pub fn extent_word(&self, header: Span, size: Option<u32>) -> Option<Extent> {
        (size.is_some() || self.has_word(header, Kind::Extent)).then(|| array(size))
    }

    pub fn parameters(&self, list: StmtList) -> Vec<Parameter> {
        self.pools
            .stmt_iter(list)
            .filter_map(|stmt| self.parameter(stmt))
            .collect()
    }

    /// The parameter that `stmt` declares, if it is a `DEFINE PARAMETER`.
    pub fn parameter(&self, stmt: &Statement) -> Option<Parameter> {
        let StatementKind::DefineParameter {
            direction,
            param_type,
        } = &stmt.kind
        else {
            return None;
        };
        // The tree does not keep the passing words of a method signature.
        let word = |word: &str| {
            self.view
                .tokens_in(stmt.span)
                .any(|t| self.is_word(t, word))
        };
        let handle = matches!(param_type, ParameterType::Handle { .. });
        let mut parameter = Parameter {
            name: String::new(),
            mode: mode(*direction),
            form: ParameterForm::Value,
            ty: None,
            extent: None,
            buffer_for: None,
            by_reference: word("by-reference"),
            by_value: handle && word("by-value"),
            bind: handle && word("bind"),
            append: handle && word("append"),
            doc: None,
        };
        let name = match param_type {
            ParameterType::Variable { name, .. }
            | ParameterType::Handle { name, .. }
            | ParameterType::Buffer { name, .. } => name.span,
        };
        let doc = self.comments().parameter(stmt.span.start, name);
        parameter.doc = doc.map(Box::new);
        match param_type {
            ParameterType::Variable {
                name,
                type_source,
                extent,
                ..
            } => {
                parameter.name = self.name(*name);
                parameter.ty = self.type_source(type_source);
                parameter.extent = extent.as_ref().map(extent_of);
            }
            ParameterType::Handle { kind, name, .. } => {
                parameter.name = self.name(*name);
                parameter.form = match kind {
                    HandleParamKind::Table => ParameterForm::Table,
                    HandleParamKind::TableHandle => ParameterForm::TableHandle,
                    HandleParamKind::Dataset => ParameterForm::Dataset,
                    HandleParamKind::DatasetHandle => ParameterForm::DatasetHandle,
                };
            }
            ParameterType::Buffer { name, target } => {
                parameter.name = self.name(*name);
                parameter.form = ParameterForm::Buffer;
                parameter.buffer_for = Some(self.name(*target));
            }
        }
        Some(parameter)
    }

    /// Whether `token` is the word `word`, in any case.
    pub fn is_word(&self, token: &oxabl_lexer::Token, word: &str) -> bool {
        token.slice(&self.view.text).eq_ignore_ascii_case(word)
    }

    pub fn annotations(&self, list: &[&oxabl_ast::Annotation]) -> Vec<Annotation> {
        list.iter()
            .map(|a| Annotation {
                name: self.name(a.name),
                qualifier: a.qualifier.map(|q| self.name(q)),
                attributes: a
                    .attributes
                    .iter()
                    .map(|attribute| Attribute {
                        name: self.name(attribute.name),
                        value: attribute.value.as_str().to_string(),
                        quoted: matches!(attribute.value, oxabl_ast::AnnotationValue::String(_)),
                    })
                    .collect(),
            })
            .collect()
    }
}

fn mode(direction: ParameterDirection) -> Mode {
    match direction {
        ParameterDirection::Input => Mode::Input,
        ParameterDirection::Output => Mode::Output,
        ParameterDirection::InputOutput => Mode::InputOutput,
        ParameterDirection::Return => Mode::Return,
    }
}

pub(crate) fn extent_of(extent: &ParameterExtent) -> Extent {
    match extent {
        ParameterExtent::Fixed(size) => array(Some(*size)),
        ParameterExtent::Indeterminate | ParameterExtent::Unresolved(_) => array(None),
    }
}

/// An array of `size` elements. The tree holds a dynamic array as size 0.
pub(crate) fn array(size: Option<u32>) -> Extent {
    Extent {
        size: size.filter(|size| *size > 0),
    }
}

/// The extent of `size` elements; 0 is no array.
pub(crate) fn extent_of_size(size: u32) -> Option<Extent> {
    (size > 0).then_some(Extent { size: Some(size) })
}

pub(crate) fn access(modifier: AccessModifier) -> Access {
    match modifier {
        AccessModifier::Public => Access::Public,
        AccessModifier::Protected => Access::Protected,
        AccessModifier::Private => Access::Private,
        AccessModifier::PackagePrivate => Access::PackagePrivate,
        AccessModifier::PackageProtected => Access::PackageProtected,
    }
}
