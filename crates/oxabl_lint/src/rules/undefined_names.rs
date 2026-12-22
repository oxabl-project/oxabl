//! The hint of an `undefined-symbol` finding (`docs/design/finding-hints.md`):
//! the routine that holds the name, else a near name that the use can see.
//!
//! It runs after the walk of the rule, so a file without findings pays nothing.

use oxabl_ast::{NameId, NodeId, Span};
use oxabl_common::{Diagnostic, FileSpan};
use oxabl_semantic::{
    AnalysisContext, NamespaceId, ScopeId, ScopeKind, Semantic, Symbol, SymbolFlags, SymbolKind,
};
use rustc_hash::FxHashMap;

use super::spelling::{Near, Speller, suggest};

/// Where a name is used, which decides what it can be.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum UseSite {
    Value,
    /// The record before a field, and of `CAN-FIND`.
    Record,
    Function,
}

impl UseSite {
    fn namespaces(self) -> &'static [NamespaceId] {
        match self {
            UseSite::Value => &[NamespaceId::Values, NamespaceId::Buffers],
            UseSite::Record => &[NamespaceId::Buffers, NamespaceId::Tables],
            UseSite::Function => &[NamespaceId::Functions],
        }
    }
}

/// A finding that can get a hint.
pub(super) struct Unresolved {
    /// Its index in the findings of the rule.
    pub diagnostic: usize,
    pub name: Box<str>,
    pub span: Span,
    /// The statement that a fix of the name changes.
    pub statement: Span,
    pub site: UseSite,
}

/// Add the hints to `diagnostics`. `routines` are the named routines of the
/// file, by the node that opens their scope.
pub(super) fn add_hints(
    diagnostics: &mut [Diagnostic],
    unresolved: &[Unresolved],
    routines: &[(NodeId, NameId)],
    sem: &Semantic,
    ctx: &AnalysisContext,
) {
    if unresolved.is_empty() {
        return;
    }
    let mut file = File {
        sem,
        ctx,
        declared: FxHashMap::default(),
        functions: Vec::new(),
        routines: routines.iter().copied().collect(),
        facts: FxHashMap::default(),
        speller: Speller::default(),
    };
    // Only a declaration of a reported name is asked for, and the length and
    // the first letter rule out most of the others.
    let mut wanted = [0u64; 128];
    for use_ in unresolved {
        let (first, length) = name_mask(&use_.name);
        wanted[first] |= length;
    }
    for (_, symbol) in sem.symbols.file_symbols() {
        if symbol.declaration == NodeId::DUMMY {
            continue;
        }
        let (first, length) = name_mask(&symbol.name);
        if wanted[first] & length != 0 {
            file.declared.entry(&symbol.name).or_default().push(symbol);
        }
        if symbol.namespace == NamespaceId::Functions {
            file.functions.push(symbol);
        }
    }
    for (use_, scope) in unresolved.iter().zip(scopes_at(sem, unresolved)) {
        let diagnostic = &mut diagnostics[use_.diagnostic];
        if let Some(hinted) = file.hint(diagnostic, use_, scope) {
            *diagnostic = hinted;
        }
    }
}

/// The first letter of a name in lower case as an index, and its length as a
/// bit: two names that differ in one of them are not the same name.
fn name_mask(name: &str) -> (usize, u64) {
    let first = name.as_bytes().first().copied().unwrap_or(0);
    (
        usize::from(first.to_ascii_lowercase() & 127),
        1 << name.len().min(63),
    )
}

/// The innermost scope of each use, in one sweep over the scopes and the uses.
fn scopes_at(sem: &Semantic, unresolved: &[Unresolved]) -> Vec<ScopeId> {
    let mut scopes: Vec<(u32, u32, ScopeId)> = sem
        .scope_tree
        .iter()
        .map(|(id, scope)| (scope.span.start, scope.span.end, id))
        .collect();
    // The spans nest, so at one start the longer scope is the outer one.
    scopes.sort_unstable_by_key(|&(start, end, id)| (start, u32::MAX - end, id.raw()));
    let mut order: Vec<usize> = (0..unresolved.len()).collect();
    order.sort_unstable_by_key(|&at| unresolved[at].span.start);

    let mut found = vec![ScopeId::ROOT; unresolved.len()];
    let mut open: Vec<(u32, ScopeId)> = Vec::new();
    let mut next = scopes.into_iter().peekable();
    for at in order {
        let offset = unresolved[at].span.start;
        while let Some((start, end, id)) = next.next_if(|&(start, ..)| start <= offset) {
            while open.last().is_some_and(|&(open_end, _)| open_end <= start) {
                open.pop();
            }
            open.push((end, id));
        }
        while open.last().is_some_and(|&(end, _)| end <= offset) {
            open.pop();
        }
        if let Some(&(_, id)) = open.last() {
            found[at] = id;
        }
    }
    found
}

struct File<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
    /// The symbols that a declaration of the file made, by their folded name:
    /// at least every one with the name of a finding.
    declared: FxHashMap<&'a str, Vec<&'a Symbol>>,
    functions: Vec<&'a Symbol>,
    routines: FxHashMap<NodeId, NameId>,
    /// The fact of one name in one routine, so that many namesakes are read
    /// once for it.
    facts: FxHashMap<(Box<str>, UseSite, ScopeId), Option<Box<str>>>,
    speller: Speller<(UseSite, ScopeId)>,
}

impl<'a> File<'a> {
    fn hint(
        &mut self,
        diagnostic: &Diagnostic,
        use_: &Unresolved,
        scope: ScopeId,
    ) -> Option<Diagnostic> {
        // A name with a dot or a path is a class or a file, not a near name.
        if use_.name.contains(['.', '/', '\\']) {
            return None;
        }
        let folded = use_.name.to_ascii_lowercase();
        let namespaces = use_.site.namespaces();
        let declared = self
            .declared
            .get(folded.as_str())
            .is_some_and(|symbols| symbols.iter().any(|s| namespaces.contains(&s.namespace)));
        // The name is spelled right, so a near name would be a wrong guess.
        if declared {
            let fact = self.elsewhere(&folded, use_.site, scope)?;
            return Some(diagnostic.clone().with_hint(fact.into()));
        }
        let near = self.near(use_, scope);
        if near == Near::None {
            return None;
        }
        let at = |span| FileSpan {
            file: self.ctx.file_id,
            span,
        };
        let mut hinted = suggest(diagnostic.clone(), near, at(use_.span), at(use_.statement));
        let written = self
            .ctx
            .source
            .get(use_.span.start as usize..use_.span.end as usize);
        if !written.is_some_and(|text| text.eq_ignore_ascii_case(&use_.name)) {
            hinted.fixes.clear();
        }
        Some(hinted)
    }

    fn near(&mut self, use_: &Unresolved, scope: ScopeId) -> Near {
        let (sem, ctx, site) = (self.sem, self.ctx, use_.site);
        let functions = &self.functions;
        let tree = &sem.scope_tree;
        // Scopes that bind nothing of the use see the same names, so they
        // share one search.
        let binds = |id: &ScopeId| {
            let bindings = &tree.get(*id).bindings;
            site.namespaces()
                .iter()
                .any(|&ns| bindings.get(ns).is_some())
        };
        let file_wide = site == UseSite::Function;
        let set = if file_wide {
            ScopeId::ROOT
        } else {
            tree.ancestors(scope).find(binds).unwrap_or(ScopeId::ROOT)
        };
        let candidates = move || {
            let bound = tree
                .ancestors(set)
                .filter(move |_| !file_wide)
                .flat_map(move |id| {
                    let scope = tree.get(id);
                    let class = scope.kind() == ScopeKind::Class;
                    site.namespaces()
                        .iter()
                        .filter_map(|&ns| scope.bindings.get(ns))
                        .flat_map(|names| names.iter())
                        .filter_map(move |(_, id)| {
                            let symbol = sem.symbols.get(id);
                            if symbol.kind == SymbolKind::BuiltIn {
                                return Some((&*symbol.name, 0));
                            }
                            if symbol.declaration == NodeId::DUMMY {
                                return None;
                            }
                            // A member of a class is visible in all of it.
                            let from = if class { 0 } else { symbol.name_span.start };
                            Some((spelling(ctx, symbol), from))
                        })
                });
            let functions = functions
                .iter()
                .filter(move |_| file_wide)
                .map(move |symbol| (spelling(ctx, symbol), 0));
            let tables = ctx
                .schema
                .tables()
                .filter(move |_| site == UseSite::Record)
                .map(|(_, table)| (table.display_name.as_str(), 0));
            bound.chain(functions).chain(tables)
        };
        // A function can be used before the text that holds it.
        let at = if file_wide { 0 } else { use_.span.start };
        self.speller.near((site, set), &use_.name, at, candidates)
    }

    /// Why `scope` does not see the declarations of `name`, when one of them
    /// is in another routine or ends with a `CATCH` block.
    fn elsewhere(&mut self, name: &str, site: UseSite, scope: ScopeId) -> Option<Box<str>> {
        let tree = &self.sem.scope_tree;
        let folded = tree.names().lookup(name)?;
        let seen = tree.ancestors(scope).any(|id| {
            let scope = tree.get(id);
            site.namespaces()
                .iter()
                .any(|&ns| scope.get_in(ns, folded).is_some())
        });
        // One that the use sees is declared after it: nothing to add.
        if seen {
            return None;
        }
        let here = tree.var_binding_scope(scope);
        let key = (Box::from(name), site, here);
        if let Some(fact) = self.facts.get(&key) {
            return fact.clone();
        }
        let namesakes = self
            .declared
            .get(name)?
            .iter()
            .filter(|symbol| site.namespaces().contains(&symbol.namespace));
        let fact = namesakes
            .clone()
            .find_map(|symbol| self.defined_in(symbol, here))
            .or_else(|| {
                let symbol = namesakes
                    .clone()
                    .find(|symbol| symbol.flags.contains(SymbolFlags::CATCH_VARIABLE))?;
                let name = spelling(self.ctx, symbol);
                Some(format!(
                    "`{name}` is the variable of a `CATCH` block and ends with it"
                ))
            })
            .map(String::into_boxed_str);
        self.facts.insert(key, fact.clone());
        fact
    }

    /// That `symbol` is in another routine than `here`.
    fn defined_in(&self, symbol: &Symbol, here: ScopeId) -> Option<String> {
        let tree = &self.sem.scope_tree;
        let holder = tree.var_binding_scope(symbol.declared_in);
        if holder == here {
            return None;
        }
        let holder = tree.get(holder);
        let named = |kind: &str| {
            let name = self.routines.get(&holder.owner_node())?;
            Some(format!("{kind} `{}`", self.ctx.pools.name(*name)))
        };
        let place = match holder.kind() {
            ScopeKind::Procedure => named("procedure")?,
            ScopeKind::Function => named("function")?,
            ScopeKind::Method => named("method")?,
            ScopeKind::Constructor => "a constructor".to_string(),
            ScopeKind::Destructor => "the destructor".to_string(),
            ScopeKind::PropertyGet | ScopeKind::PropertySet => "a property".to_string(),
            ScopeKind::Trigger => "a trigger block".to_string(),
            _ => return None,
        };
        let name = spelling(self.ctx, symbol);
        Some(format!("`{name}` is defined in {place}, not here"))
    }
}

/// The name of `symbol` as its declaration writes it.
fn spelling<'a>(ctx: &AnalysisContext<'a>, symbol: &'a Symbol) -> &'a str {
    let span = symbol.name_span;
    ctx.source
        .get(span.start as usize..span.end as usize)
        .filter(|text| text.eq_ignore_ascii_case(&symbol.name))
        .unwrap_or(&symbol.name)
}
