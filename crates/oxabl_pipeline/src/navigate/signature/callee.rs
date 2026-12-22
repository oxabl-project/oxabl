//! The declarations that a call may reach, as signature help reads them,
//! for the call fill of completion (`docs/design/call-fill.md`).

use std::ops::Range;
use std::path::Path;

use oxabl_ast::{NodeId, ParameterType, Statement, StatementKind};
use oxabl_semantic::{Overload, ParamMode, ScopeKind, SymbolId, SymbolKind};

use super::super::hover::{find_declaration, find_doc, full_function_name};
use super::{CalleeKind, Resolver, Sig, builtin_table_sigs};
use crate::keyword_docs::DocKind;
use crate::navigate::Navigation;

/// The keyword a call writes before an argument, after its mode.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArgumentKeyword {
    None,
    Buffer,
    Table,
    TableHandle,
    Dataset,
    DatasetHandle,
}

/// One parameter of a declaration, as a call to it writes the argument.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CalleeParameter {
    /// The name the declaration gives it. For a built-in function, and for
    /// an unnamed parameter, its text in the signature without the mode.
    pub name: String,
    /// `None` when the declaration does not state it.
    pub mode: Option<ParamMode>,
    pub keyword: ArgumentKeyword,
    /// The syntax of a built-in function puts it in brackets.
    pub optional: bool,
    /// An include of shared parameters, which stands for every parameter it
    /// declares. `name` is its reference as the declaration writes it.
    pub include: bool,
}

/// One declaration that a call may reach, with the parameters signature help
/// shows for it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Callee {
    pub label: String,
    pub parameters: Vec<CalleeParameter>,
}

/// The declarations that the call a `(` opens may reach.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallAt {
    /// The call is the argument list of a `RUN` statement.
    pub run: bool,
    pub callees: Vec<Callee>,
}

impl Sig {
    /// One parameter for each entry of the label: a parameter include is one
    /// entry, as the fill writes it (`docs/design/call-fill.md`).
    fn callee(&self) -> Option<Callee> {
        assert_eq!(self.slots.len(), self.info.parameters.len());
        let label = &self.info.label;
        // Only the syntax of a built-in function marks optional parts.
        let optional_from = label.find('[').filter(|_| !self.modes_known);
        let mut params = self.params.iter();
        let mut parameters = Vec::with_capacity(self.slots.len());
        for (slot, range) in self.slots.iter().zip(&self.info.parameters) {
            if let Some((reference, _)) = &slot.include {
                // The include takes the arguments of all its parameters.
                for _ in 0..slot.width {
                    params.next()?;
                }
                parameters.push(CalleeParameter {
                    name: reference.clone(),
                    mode: None,
                    keyword: ArgumentKeyword::None,
                    optional: false,
                    include: true,
                });
                continue;
            }
            let param = params.next()?;
            let text = label.get(range.clone()).unwrap_or_default();
            parameters.push(CalleeParameter {
                name: param.name.clone().unwrap_or_else(|| without_mode(text)),
                mode: param.mode,
                keyword: param.keyword,
                optional: optional_from.is_some_and(|at| range.start > at),
                include: false,
            });
        }
        Some(Callee {
            label: label.clone(),
            parameters,
        })
    }
}

/// The text of an unnamed parameter in a signature, without its mode.
fn without_mode(text: &str) -> String {
    let text = text.trim();
    match text.split_once(char::is_whitespace) {
        Some((first, rest))
            if ["INPUT", "OUTPUT", "INPUT-OUTPUT"]
                .iter()
                .any(|mode| first.eq_ignore_ascii_case(mode)) =>
        {
            rest.trim().to_string()
        }
        _ => text.to_string(),
    }
}

/// The keyword a call writes before the argument of the parameter
/// `statement` defines.
pub(super) fn argument_keyword(statement: &Statement) -> ArgumentKeyword {
    use oxabl_ast::HandleParamKind;
    match &statement.kind {
        StatementKind::DefineParameter { param_type, .. } => match param_type {
            ParameterType::Variable { .. } => ArgumentKeyword::None,
            ParameterType::Buffer { .. } => ArgumentKeyword::Buffer,
            ParameterType::Handle { kind, .. } => match kind {
                HandleParamKind::Table => ArgumentKeyword::Table,
                HandleParamKind::TableHandle => ArgumentKeyword::TableHandle,
                HandleParamKind::Dataset => ArgumentKeyword::Dataset,
                HandleParamKind::DatasetHandle => ArgumentKeyword::DatasetHandle,
            },
        },
        _ => ArgumentKeyword::None,
    }
}

impl Navigation<'_, '_> {
    /// Whether the unit declares a class or an interface. Read from the
    /// analysis: a parse of the unit is too slow for a completion request.
    fn declares_class(&self) -> bool {
        *self.declares_class.get_or_init(|| {
            self.model
                .semantic
                .scope_tree
                .iter()
                .any(|(_, scope)| matches!(scope.kind(), ScopeKind::Class | ScopeKind::Interface))
        })
    }

    /// The declarations that the call around byte `offset` of `file` may
    /// reach, read as [`Self::signature_help`] reads them, for the call fill.
    pub fn callees_at(&self, file: &Path, offset: u32) -> Option<CallAt> {
        let resolver = Resolver::new(self);
        let (call, _, sigs) = self.resolved_call(&resolver, file, offset)?;
        Some(CallAt {
            run: call.kind == CalleeKind::Run,
            callees: sigs.iter().map(Sig::callee).collect::<Option<_>>()?,
        })
    }

    /// The declaration of the internal procedure or user function `sym` of
    /// the unit, as signature help reads it when a call resolves to it, and
    /// the bytes of its statement in the expanded text. `None` for a method
    /// and for a declaration that oxabl may not read whole.
    pub fn declared_callee(&self, sym: SymbolId) -> Option<(Callee, Range<u32>)> {
        let symbols = &self.model.semantic.symbols;
        let symbol = symbols.get(sym);
        if !matches!(symbol.kind, SymbolKind::Procedure | SymbolKind::Function)
            || symbols.is_method(sym)
            || symbol.declaration == NodeId::DUMMY
            || symbols.member_file(sym).is_some()
        {
            return None;
        }
        let parsed = self.parsed();
        let found = find_declaration(
            &parsed.program.pools,
            parsed.program.statements,
            symbol.name_span,
        )?;
        let span = found.statement.span.start..found.statement.span.end;
        let sig = Resolver::new(self).unit_sig(symbol.name_span)?;
        Some((sig.callee()?, span))
    }

    /// Whether a class of the unit names a parent class. The analysis knows
    /// the overloads that a parent adds to a method only for a call it
    /// resolved, so the declarations of such a unit's methods are not whole
    /// before the call is written.
    pub(crate) fn unit_inherits(&self) -> bool {
        let symbols = &self.model.semantic.symbols;
        symbols.iter().any(|(sym, symbol)| {
            symbol.kind == SymbolKind::Class
                && symbols
                    .supertypes(sym)
                    .is_some_and(|supers| supers.inherits.is_some())
        })
    }

    /// The declarations of the method set that `sym` names, with the bytes of
    /// each statement in the expanded text. `None` unless the unit declares
    /// every member of the set itself: a method of a class file or a built-in
    /// class is read from its file after the insert. The caller checks
    /// [`Self::unit_inherits`] first.
    pub(crate) fn declared_method_callees(
        &self,
        sym: SymbolId,
    ) -> Option<(Vec<Callee>, Vec<Range<u32>>)> {
        let symbols = &self.model.semantic.symbols;
        if !symbols.is_method(sym) {
            return None;
        }
        let parsed = self.parsed();
        let resolver = Resolver::new(self);
        let mut callees = Vec::new();
        let mut spans = Vec::new();
        for candidate in symbols.overloads(sym).iter() {
            // A row of the catalog is a member that the unit does not declare.
            let Overload::Symbol(candidate) = candidate else {
                return None;
            };
            let symbol = symbols.get(candidate);
            if symbol.declaration == NodeId::DUMMY || symbols.member_file(candidate).is_some() {
                return None;
            }
            let found = find_declaration(
                &parsed.program.pools,
                parsed.program.statements,
                symbol.name_span,
            )?;
            spans.push(found.statement.span.start..found.statement.span.end);
            callees.push(resolver.unit_sig(symbol.name_span)?.callee()?);
        }
        (!callees.is_empty()).then_some((callees, spans))
    }

    /// The syntaxes of the built-in function `name` that signature help
    /// shows. `None` for a name that is not reserved when a routine of that
    /// name may hide it anywhere in the unit: a routine the unit declares,
    /// an include read alone, lost include text, or a class.
    pub fn builtin_callees(&self, name: &str) -> Option<Vec<Callee>> {
        let full = full_function_name(name);
        let doc = find_doc(DocKind::Function, full)?;
        if !doc.reserved {
            let tree = &self.model.semantic.scope_tree;
            let root = oxabl_semantic::ScopeId::ROOT;
            let declared = [
                oxabl_semantic::NamespaceId::Functions,
                oxabl_semantic::NamespaceId::Procedures,
            ]
            .into_iter()
            .any(|ns| tree.resolve_name(root, ns, full).is_some());
            if declared
                || self
                    .run
                    .file()
                    .is_some_and(oxabl_workspace::is_include_fragment)
                || self.expanded.lost_include_text()
                || self.declares_class()
            {
                return None;
            }
        }
        builtin_table_sigs(full, doc)?
            .iter()
            .map(Sig::callee)
            .collect::<Option<_>>()
    }
}
