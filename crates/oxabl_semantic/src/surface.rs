//! The members a class offers a receiver: its own and its supertypes', as the
//! role of the receiver reaches them, for a class of any origin: a class of the
//! analysed file, a class of the workspace and a built-in class. Code
//! completion after `obj:` and in a class body reads it.
//!
//! The rules are the ones of `docs/design/class-members.md` (access, static
//! and completeness), and the walk of the supertypes is the one of the resolve
//! pass ([`lookup_supertype_with`](crate::resolve::lookup_supertype_with) and a
//! visited set), so completion offers what go to definition resolves. A
//! built-in supertype ends the walk: the flattened surface of the type
//! (`Catalog::surface`) and the shared tails hold the rest, and they are read
//! in place, with no list of their members.

use std::sync::Arc;

use oxabl_ast::{AccessModifier, NodeId};
use rustc_hash::{FxHashMap, FxHashSet};
use smallvec::SmallVec;

use crate::builtin::{
    BuiltinMemberId, BuiltinMemberKind, BuiltinNameId, BuiltinParam, BuiltinTypeId, Catalog,
    MemberView, Tail, object_type,
};
use crate::index::ImportCandidate;
use crate::resolve::{Sameness, SupertypeLookup, lookup_supertype_in, workspace_vs_builtin};
use crate::{
    ClassDescriptor, ClassKind, ImportContext, IndexAnswer, IndexName, IndexedFileId,
    MemberDescriptor, MemberParam, MemberParamShape, MemberType, NamespaceId, ResolvedType,
    ScopeKind, Semantic, SymbolFlags, SymbolId, SymbolKind, SymbolTable, WorkspaceIndex,
};

/// Classes and their own members, by qualified name: the workspace index
/// ([`WorkspaceClasses`]). The built-in classes are not a source: the walk
/// reads the shipped catalog when a supertype name means a built-in type.
pub trait ClassSource {
    /// The class or interface `name`.
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>>;
    /// The members `name` declares itself, in declaration order.
    fn class_members(&self, name: &IndexName) -> IndexAnswer<Arc<[MemberDescriptor]>>;
    /// The classes, interfaces and enums whose qualified name starts with
    /// `package` (for example `"app.models."`, or `""` for the root), for type
    /// completion. `complete` is false when the source cannot list them all.
    fn classes_in(&self, package: &str) -> ClassList;
    /// Whether a miss of [`Self::class`] is a fact: the source looked for the
    /// class on the paths where it can be. A built-in type is the answer for a
    /// name only when every earlier candidate of the name was looked up. Defaults
    /// to `true`.
    fn searches_paths(&self) -> bool {
        true
    }
}

/// A class, interface or enum that a [`ClassSource`] lists.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassListing {
    /// The qualified name as the source spells it.
    pub name: String,
    /// `None` when the file reads no kind from its header (an include
    /// reference or a directive comes before it).
    pub kind: Option<ClassKind>,
    /// `NEW` cannot make the class. For a class of the workspace: it is
    /// abstract. For a built-in class: it is abstract or has no public
    /// constructor.
    pub is_abstract: bool,
    /// A class that no class inherits.
    pub is_final: bool,
}

/// The answer of [`ClassSource::classes_in`].
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ClassList {
    pub classes: Vec<ClassListing>,
    /// False when the source cannot list every class of the package.
    pub complete: bool,
}

/// A [`ClassSource`] over a [`WorkspaceIndex`]. The index cannot list classes:
/// [`ClassSource::classes_in`] answers an empty, incomplete list, and type
/// completion reads the class listing of the daemon instead.
pub struct WorkspaceClasses<'a>(pub &'a dyn WorkspaceIndex);

impl ClassSource for WorkspaceClasses<'_> {
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        self.0.class(name)
    }

    fn class_members(&self, name: &IndexName) -> IndexAnswer<Arc<[MemberDescriptor]>> {
        self.0.class_members(name)
    }

    fn classes_in(&self, _package: &str) -> ClassList {
        ClassList::default()
    }

    fn searches_paths(&self) -> bool {
        self.0.searches_any_path()
    }
}

/// The class whose members are wanted.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ClassRef {
    /// A class or interface declared in the analysed file.
    Local(SymbolId),
    /// A class by qualified name, from a class source.
    Named(IndexName),
    /// A built-in type of the shipped catalog. Its flattened surface is read
    /// in place. A value or a type name of a built-in class is read from
    /// outside, as the resolve pass reads it: `inside` is false, and the
    /// `PUBLIC` members are reached.
    Builtin(BuiltinTypeId),
}

impl ClassRef {
    /// The class that class symbol `sym` stands for: a class of this file, a
    /// class the resolve pass found in the index, or a built-in type. `None`
    /// for any other symbol.
    pub fn of(symbols: &SymbolTable, sym: SymbolId) -> Option<ClassRef> {
        if let Some(ty) = symbols.builtin_class(sym) {
            return Some(ClassRef::Builtin(ty));
        }
        if let Some(name) = symbols.indexed_class_name(sym) {
            return Some(ClassRef::Named(name.clone()));
        }
        let symbol = symbols.get(sym);
        (symbol.declaration != NodeId::DUMMY
            && matches!(symbol.kind, SymbolKind::Class | SymbolKind::Interface))
        .then_some(ClassRef::Local(sym))
    }
}

/// How a receiver reaches its class. The same four roles as
/// `class-members.md`, "Receivers".
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MemberReach {
    /// A value of the class: instance members.
    Instance,
    /// The type name: static members.
    TypeName,
    /// The type name of a class that the class of the body inherits from:
    /// its static members, the `PROTECTED` ones included.
    ParentTypeName,
    /// `THIS-OBJECT` in the class body: instance members, the own private ones
    /// included.
    ThisObject,
    /// `SUPER` in the class body: the instance members the class inherits.
    Super,
}

/// One member name as a receiver reaches it.
#[derive(Debug, Clone)]
pub struct SurfaceMember {
    /// The name as the declaring file spells it. For a member of a class of
    /// the analysed file, the folded name: its spelling is in the analysed
    /// text (see [`MemberOrigin::Local`]).
    pub name: String,
    /// `Function` for a method, `Property`, `Variable` (a data member),
    /// `Event`, `TempTable`, `Buffer`, `Dataset` or `DataSource`.
    pub kind: SymbolKind,
    /// The access of the nearest declaration. For a data member of a class of
    /// the analysed file it is `Private` whatever it wrote: the symbol table
    /// keeps no access for a data member, and the own level is always
    /// reachable.
    pub access: AccessModifier,
    pub is_static: bool,
    /// The nearest class that declares it, qualified.
    pub declared_in: String,
    /// Whether that class is an enum, so a static property is an enum member.
    pub declared_in_enum: bool,
    /// One entry for each overload of a method of the analysed file or of the
    /// workspace, one entry for any other member. Empty for a member of the
    /// built-in catalog ([`MemberOrigin::Builtin`]).
    pub signatures: Vec<MemberSignature>,
    /// The rows of the built-in catalog that the member has: the overloads of
    /// a method that the built-in levels add (those with the parameter types of
    /// a nearer declaration are left out), or the one row of a built-in member.
    /// Zero when no built-in level gave the name.
    pub builtin_rows: u16,
    /// Where the documentation of `completionItem/resolve` comes from.
    pub origin: MemberOrigin,
}

/// The type and parameters of one declaration of a member.
#[derive(Debug, Clone)]
pub struct MemberSignature {
    pub ty: MemberType,
    /// The parameters of a method. `None` for any other member and for a
    /// method whose list is not known.
    pub params: Option<Arc<[MemberParam]>>,
    /// The class `ty` names, when the analysis already resolved it (a member
    /// of a class of the analysed file).
    pub class: Option<ClassRef>,
}

/// Where a member is declared.
#[derive(Debug, Clone)]
pub enum MemberOrigin {
    /// A class of the analysed file. The symbol is the anchor of the overload
    /// set of a method.
    Local(SymbolId),
    /// A class file of the workspace, and the imports its types are written
    /// under.
    Workspace {
        file: IndexedFileId,
        imports: Arc<ImportContext>,
    },
    /// A row of the built-in catalog: the nearest row of the name. The member
    /// has no [`MemberSignature`]: the row gives the types and the parameters,
    /// and [`SurfaceMember::builtin_rows`] counts the rows.
    Builtin(BuiltinMemberId),
}

/// The members a receiver reaches, nearest class first, and whether the list
/// is whole.
#[derive(Debug, Clone, Default)]
pub struct ClassSurface {
    pub members: Vec<SurfaceMember>,
    /// False when a member can be missing: a supertype that was not read, a
    /// level whose member list is not whole (a built-in type that the catalog
    /// does not hold whole too), a cycle in the inheritance, and a method that
    /// a built-in level may hide.
    pub complete: bool,
}

/// One declaration on a level of the walk.
struct Declared {
    name: String,
    folded: String,
    kind: SymbolKind,
    access: AccessModifier,
    is_static: bool,
    signature: MemberSignature,
    origin: MemberOrigin,
    /// The imports of the file that declares it, for the names of its
    /// parameter types.
    imports: Arc<ImportContext>,
}

/// One class of the walk and the members it declares itself.
struct Level {
    name: String,
    is_enum: bool,
    members: Vec<Declared>,
}

/// What the walk reads for a class, before it reads the members.
struct Header {
    name: String,
    kind: ClassKind,
    is_abstract: bool,
    imports: Arc<ImportContext>,
    inherits: Option<String>,
    implements: Vec<String>,
}

impl Header {
    fn of(descriptor: &ClassDescriptor) -> Header {
        Header {
            name: descriptor.name.as_written().to_string(),
            kind: descriptor.kind,
            is_abstract: descriptor.is_abstract,
            imports: Arc::clone(&descriptor.imports),
            inherits: descriptor
                .inherits
                .as_ref()
                .map(|n| n.as_written().to_string()),
            implements: descriptor
                .implements
                .iter()
                .map(|n| n.as_written().to_string())
                .collect(),
        }
    }
}

/// The most supertype classes the walk reads for one surface, each counted
/// once. A hierarchy with more is not one oxabl lists: the surface is then
/// incomplete.
pub const MAX_SUPERTYPES: usize = 64;

/// The members `reach` gives for `class`, own and inherited, nearest first.
///
/// `inside` says that the cursor is in the body of `class` (a class of the
/// analysed file): its private members are then reachable through an instance
/// or the type name, as in the compiler. `THIS-OBJECT` and `SUPER` are inside
/// by their nature.
pub fn class_surface(
    semantic: &Semantic,
    source: &dyn ClassSource,
    class: ClassRef,
    reach: MemberReach,
    inside: bool,
) -> ClassSurface {
    let inside = inside || matches!(reach, MemberReach::ThisObject | MemberReach::Super);
    debug_assert!(!(inside && reach == MemberReach::ParentTypeName));
    let symbols = &semantic.symbols;
    let mut surface = ClassSurface {
        members: Vec::new(),
        complete: true,
    };
    let mut levels: Vec<Level> = Vec::new();
    let mut visited: FxHashSet<String> = FxHashSet::default();
    // The supertype names still to read, with the imports of the file that
    // wrote each and whether it is on the `INHERITS` chain.
    let mut queue: std::collections::VecDeque<(String, Arc<ImportContext>, bool)> =
        std::collections::VecDeque::new();
    let mut chain: FxHashSet<String> = FxHashSet::default();

    let start = match &class {
        ClassRef::Local(sym) => local_header(symbols, *sym).map(|header| (header, None)),
        ClassRef::Named(name) => match source.class(name) {
            IndexAnswer::Found(descriptor) => {
                Some((Header::of(&descriptor), Some(Arc::clone(&descriptor))))
            }
            _ => None,
        },
        ClassRef::Builtin(ty) => return builtin_surface(source, *ty, reach, inside),
    };
    let Some((header, descriptor)) = start else {
        surface.complete = false;
        return surface;
    };
    // A supertype of an interface or an abstract class that was not read can
    // hold members a concrete class declares itself.
    let needs_interfaces = header.kind == ClassKind::Interface || header.is_abstract;
    visited.insert(header.name.to_ascii_lowercase());
    chain.insert(header.name.to_ascii_lowercase());
    if let Some(parent) = &header.inherits {
        queue.push_back((parent.clone(), Arc::clone(&header.imports), true));
    }
    for parent in &header.implements {
        queue.push_back((parent.clone(), Arc::clone(&header.imports), false));
    }
    if reach != MemberReach::Super {
        match (&class, &descriptor) {
            (ClassRef::Local(sym), _) => {
                levels.push(local_level(symbols, &semantic.scope_tree, *sym));
            }
            (ClassRef::Named(name), Some(descriptor)) => {
                match named_level(source, name, descriptor, &header) {
                    Some((level, whole)) => {
                        surface.complete &= whole;
                        levels.push(level);
                    }
                    None => surface.complete = false,
                }
            }
            (ClassRef::Named(_), None) => surface.complete = false,
            // Returned above.
            (ClassRef::Builtin(_), _) => {}
        }
    }
    // The built-in classes that the walk reached, nearest first.
    let mut builtins: Vec<BuiltinTypeId> = Vec::new();

    let mut read = 0usize;
    while let Some((raw, imports, superclass)) = queue.pop_front() {
        let unread = |surface: &mut ClassSurface| {
            if superclass || needs_interfaces {
                surface.complete = false;
            }
        };
        let name = match lookup_supertype_in(source, &imports, &raw) {
            SupertypeLookup::Class(name) => name,
            // A built-in type ends the walk: its flattened surface holds the rest. The members
            // of `Progress.Lang.Object` are a tail of every surface.
            SupertypeLookup::Builtin(ty) => {
                if !Catalog::shipped().ty(ty).is_complete() {
                    unread(&mut surface);
                }
                if Some(ty) != object_type() && !builtins.contains(&ty) {
                    builtins.push(ty);
                }
                continue;
            }
            SupertypeLookup::Assembly => {
                unread(&mut surface);
                continue;
            }
            SupertypeLookup::Missing { root_object, .. } => {
                if !root_object {
                    unread(&mut surface);
                }
                continue;
            }
        };
        let folded = name.as_str().to_string();
        if superclass && !chain.insert(folded.clone()) {
            // A cycle does not compile: every member is in doubt.
            surface.complete = false;
        }
        if !visited.insert(folded) {
            continue;
        }
        read += 1;
        if read > MAX_SUPERTYPES {
            surface.complete = false;
            break;
        }
        let IndexAnswer::Found(descriptor) = source.class(&name) else {
            unread(&mut surface);
            continue;
        };
        let parent = Header::of(&descriptor);
        if let Some(next) = &parent.inherits {
            queue.push_back((next.clone(), Arc::clone(&parent.imports), superclass));
        }
        for next in &parent.implements {
            queue.push_back((next.clone(), Arc::clone(&parent.imports), false));
        }
        match named_level(source, &name, &descriptor, &parent) {
            Some((level, whole)) => {
                surface.complete &= whole;
                levels.push(level);
            }
            None => unread(&mut surface),
        }
    }

    // An `ENUM` of the workspace has the implicit methods of an enum.
    let user_enum = header.kind == ClassKind::Enum;
    if user_enum
        && let Some(base) = Catalog::shipped().type_named("Progress.Lang", "Enum")
        && !builtins.contains(&base)
    {
        builtins.push(base);
    }
    let built = BuiltinLevels {
        types: builtins,
        user_enum,
        own: false,
    };
    let (members, open) = reachable(source, levels, reach, inside, &built);
    surface.complete &= !open;
    surface.members = members;
    surface
}

/// The surface of a built-in type: its flattened surface and the tails, read in place.
fn builtin_surface(
    source: &dyn ClassSource,
    ty: BuiltinTypeId,
    reach: MemberReach,
    inside: bool,
) -> ClassSurface {
    let built = BuiltinLevels {
        types: vec![ty],
        user_enum: false,
        own: reach != MemberReach::Super,
    };
    let (members, open) = reachable(source, Vec::new(), reach, inside, &built);
    ClassSurface {
        members,
        complete: Catalog::shipped().ty(ty).is_complete() && !open,
    }
}

/// The class `member` evaluates to when it is read: a property or data
/// member, or a method called. `None` when its type is not a class, when the
/// declarations of a method do not all name the same class, and when the class
/// is not one the workspace supplies.
pub fn member_class(
    source: &dyn ClassSource,
    member: &SurfaceMember,
    call: bool,
) -> Option<ClassRef> {
    let wanted = if call {
        member.kind == SymbolKind::Function
    } else {
        matches!(member.kind, SymbolKind::Property | SymbolKind::Variable)
    };
    if !wanted {
        return None;
    }
    let mut found: Option<ClassRef> = None;
    for signature in &member.signatures {
        let class = match (&signature.class, &signature.ty, &member.origin) {
            (Some(class), _, _) => class.clone(),
            (None, MemberType::Named(raw), MemberOrigin::Workspace { imports, .. }) => {
                resolve_named(source, imports, raw.as_written())?
            }
            _ => return None,
        };
        match &found {
            Some(first) if *first != class => return None,
            _ => found = Some(class),
        }
    }
    found
}

/// The class the name `raw`, written in a file with `imports`, means: the
/// first candidate the source knows or the built-in type, in the order the
/// AVM tries them.
pub fn resolve_named(
    source: &dyn ClassSource,
    imports: &ImportContext,
    raw: &str,
) -> Option<ClassRef> {
    match lookup_supertype_in(source, imports, raw) {
        SupertypeLookup::Class(name) => Some(ClassRef::Named(name)),
        SupertypeLookup::Builtin(ty) => Some(ClassRef::Builtin(ty)),
        SupertypeLookup::Assembly | SupertypeLookup::Missing { .. } => None,
    }
}

fn local_header(symbols: &SymbolTable, sym: SymbolId) -> Option<Header> {
    let symbol = symbols.get(sym);
    if symbol.declaration == NodeId::DUMMY {
        return None;
    }
    let supers = symbols.supertypes(sym);
    let written = |s: &crate::SupertypeRef| s.name.as_written().to_string();
    Some(Header {
        name: symbol.name.to_string(),
        kind: if symbol.kind == SymbolKind::Interface {
            ClassKind::Interface
        } else {
            ClassKind::Class
        },
        is_abstract: symbol.flags.contains(SymbolFlags::ABSTRACT),
        imports: symbols.imports().cloned().unwrap_or_default(),
        inherits: supers.and_then(|s| s.inherits.as_ref().map(written)),
        implements: supers
            .map(|s| s.implements.iter().map(written).collect())
            .unwrap_or_default(),
    })
}

/// The members a class of the analysed file declares itself, from its body
/// scope.
fn local_level(symbols: &SymbolTable, tree: &crate::ScopeTree, class: SymbolId) -> Level {
    let symbol = symbols.get(class);
    let kind = if symbol.kind == SymbolKind::Interface {
        ScopeKind::Interface
    } else {
        ScopeKind::Class
    };
    let mut level = Level {
        name: symbol.name.to_string(),
        is_enum: false,
        members: Vec::new(),
    };
    let imports = symbols.imports().cloned().unwrap_or_default();
    let Some(scope) = tree.child(symbol.declared_in, symbol.declaration, kind) else {
        return level;
    };
    let held = tree.get(scope);
    let mut bound: Vec<SymbolId> = Vec::new();
    for ns in [
        NamespaceId::Values,
        NamespaceId::Functions,
        NamespaceId::Events,
        NamespaceId::Buffers,
    ] {
        if let Some(map) = held.bindings.get(ns) {
            bound.extend(map.iter().map(|(_, sym)| sym));
        }
    }
    bound.sort_unstable_by_key(|sym| sym.raw());
    for anchor in bound {
        let anchor_symbol = symbols.get(anchor);
        if anchor_symbol.declaration == NodeId::DUMMY {
            continue;
        }
        match anchor_symbol.kind {
            SymbolKind::Function if symbols.is_method(anchor) => {
                let overloads = symbols
                    .method_overloads(anchor)
                    .map_or_else(|| vec![anchor], <[SymbolId]>::to_vec);
                for overload in overloads {
                    level.members.push(local_declared(
                        symbols,
                        overload,
                        anchor,
                        Arc::clone(&imports),
                    ));
                }
            }
            SymbolKind::Property
            | SymbolKind::Variable
            | SymbolKind::Event
            | SymbolKind::TempTable
            | SymbolKind::Buffer
            | SymbolKind::Dataset
            | SymbolKind::DataSource => level.members.push(local_declared(
                symbols,
                anchor,
                anchor,
                Arc::clone(&imports),
            )),
            _ => {}
        }
    }
    level
}

fn local_declared(
    symbols: &SymbolTable,
    sym: SymbolId,
    anchor: SymbolId,
    imports: Arc<ImportContext>,
) -> Declared {
    let symbol = symbols.get(sym);
    let flags = symbol.flags;
    let access = if flags.contains(SymbolFlags::PRIVATE) {
        AccessModifier::Private
    } else if flags.contains(SymbolFlags::PROTECTED) {
        if flags.contains(SymbolFlags::PACKAGE_PRIVATE) {
            AccessModifier::PackageProtected
        } else {
            AccessModifier::Protected
        }
    } else if flags.contains(SymbolFlags::PACKAGE_PRIVATE) {
        AccessModifier::PackagePrivate
    } else if flags.contains(SymbolFlags::PUBLIC) {
        AccessModifier::Public
    } else {
        // A data member keeps no access in the symbol table. The own level
        // of a surface is always reachable, so no reader depends on it.
        AccessModifier::Private
    };
    let (ty, class) = match &symbol.data_type {
        None => (MemberType::Untyped, None),
        Some(ResolvedType::Class(class_sym)) => {
            let class = ClassRef::of(symbols, *class_sym);
            let name = match &class {
                Some(ClassRef::Named(name)) => name.clone(),
                _ => IndexName::new(&symbols.get(*class_sym).name),
            };
            (MemberType::Named(name), class)
        }
        Some(ty) => (
            MemberType::portable(ty.clone())
                .or_else(|| MemberType::portable(ResolvedType::Unknown))
                .unwrap_or(MemberType::Untyped),
            None,
        ),
    };
    let folded = symbol.name.to_string();
    Declared {
        name: folded.clone(),
        folded,
        kind: symbol.kind,
        access,
        is_static: flags.contains(SymbolFlags::STATIC),
        signature: MemberSignature {
            ty,
            params: symbols.method_param_decls(sym).cloned(),
            class,
        },
        origin: MemberOrigin::Local(anchor),
        imports,
    }
}

/// The members the class `name` declares itself, and whether the list is
/// whole. `None` when the source cannot list them.
fn named_level(
    source: &dyn ClassSource,
    name: &IndexName,
    descriptor: &ClassDescriptor,
    header: &Header,
) -> Option<(Level, bool)> {
    let IndexAnswer::Found(members) = source.class_members(name) else {
        return None;
    };
    let level = Level {
        name: header.name.clone(),
        is_enum: header.kind == ClassKind::Enum,
        members: members
            .iter()
            .map(|member| Declared {
                name: member.name.as_written().to_string(),
                folded: member.name.as_str().to_string(),
                kind: member.kind,
                access: member.access,
                is_static: member.is_static,
                signature: MemberSignature {
                    ty: member.ty.clone(),
                    params: member.params.clone(),
                    class: None,
                },
                origin: MemberOrigin::Workspace {
                    file: descriptor.file,
                    imports: Arc::clone(&descriptor.imports),
                },
                imports: Arc::clone(&descriptor.imports),
            })
            .collect(),
    };
    Some((level, descriptor.members_complete))
}

/// Whether a member declared with `access` on level `depth` is reachable.
/// `subclass` is the type name of a parent, read from inside a subclass.
fn is_reachable(access: AccessModifier, depth: usize, inside: bool, subclass: bool) -> bool {
    match (inside, depth) {
        // The own members of the class the cursor is in.
        (true, 0) => true,
        // What a subclass inherits. The index does not model packages, so a
        // `PACKAGE-PROTECTED` member is left out, not guessed.
        (true, _) => matches!(access, AccessModifier::Public | AccessModifier::Protected),
        (false, _) => {
            access == AccessModifier::Public || (subclass && access == AccessModifier::Protected)
        }
    }
}

/// The parameters of a method with each class name resolved, so that two
/// spellings of one type compare equal. A name that does not resolve (a .NET
/// type, a class the source lacks) keeps its written spelling, so two equal
/// spellings still compare equal.
fn canonical_params(
    source: &dyn ClassSource,
    imports: &ImportContext,
    params: &[MemberParam],
) -> Vec<MemberParam> {
    params
        .iter()
        .map(|param| match &param.shape {
            MemberParamShape::Value(MemberType::Named(raw)) => {
                match canonical_class(source, imports, raw.as_written()) {
                    Some(name) => MemberParam {
                        mode: param.mode,
                        shape: MemberParamShape::Value(MemberType::Named(name)),
                    },
                    None => param.clone(),
                }
            }
            _ => param.clone(),
        })
        .collect()
}

/// The class the name `raw` means in a file with `imports`: a class of the
/// source, or a built-in one. `None` when no candidate is a class.
fn canonical_class(
    source: &dyn ClassSource,
    imports: &ImportContext,
    raw: &str,
) -> Option<IndexName> {
    for candidate in imports.candidates(raw) {
        let ImportCandidate::Name(name) = candidate else {
            return None;
        };
        if !matches!(source.class(&name), IndexAnswer::NotFound)
            || crate::index::builtin_type_named(name.as_written()).is_some()
        {
            return Some(name);
        }
    }
    None
}

/// The built-in classes that a surface reads after its levels of the workspace.
struct BuiltinLevels {
    /// The built-in classes the walk reached, nearest first. Each one's flattened surface
    /// holds the members of its own supertypes.
    types: Vec<BuiltinTypeId>,
    /// The class is an `ENUM` of the workspace: it has the implicit methods of an enum.
    user_enum: bool,
    /// The first type is the class that the surface is of, not a supertype.
    own: bool,
}

/// The entries of a surface while its levels are merged.
struct Merge<'a> {
    source: &'a dyn ClassSource,
    /// The role: a type name reaches the static members only.
    statik: bool,
    /// The cursor is in the body of the class.
    inside: bool,
    /// The type name of a parent, read from inside a subclass.
    subclass: bool,
    out: Vec<SurfaceMember>,
    /// The imports of the declaring file of each signature of each entry.
    declared_under: Vec<Vec<Arc<ImportContext>>>,
    /// The rows of the catalog of each entry that a built-in level gave.
    rows: Vec<SmallVec<[BuiltinMemberId; 1]>>,
    /// Where each folded name is in `out`; a method and a value of one name are two entries.
    at: FxHashMap<(bool, String), usize>,
    /// Where each name of a built-in level is in `out`.
    at_row: FxHashMap<(bool, BuiltinNameId), usize>,
    /// The names that any row of a built-in level has, whatever its access or its static
    /// rule: a tail gives no name that a level gave, as the resolve pass reads a miss only.
    named: FxHashSet<BuiltinNameId>,
    /// A method that a built-in level may hide, with a parameter list oxabl cannot compare.
    open: bool,
}

/// The members of `levels` and of the built-in classes that `reach` reaches, one entry for
/// each name (a method gathers its overloads from every level), and whether a built-in method
/// may be hidden by a declaration that oxabl cannot compare.
fn reachable(
    source: &dyn ClassSource,
    levels: Vec<Level>,
    reach: MemberReach,
    inside: bool,
    built: &BuiltinLevels,
) -> (Vec<SurfaceMember>, bool) {
    // `Super` skips the own level, so the first level it holds is a parent.
    let first_depth = usize::from(reach == MemberReach::Super);
    let mut merge = Merge {
        source,
        statik: matches!(reach, MemberReach::TypeName | MemberReach::ParentTypeName),
        inside,
        subclass: reach == MemberReach::ParentTypeName,
        out: Vec::new(),
        declared_under: Vec::new(),
        rows: Vec::new(),
        at: FxHashMap::default(),
        at_row: FxHashMap::default(),
        named: FxHashSet::default(),
        open: false,
    };
    let user_levels = levels.len();
    for (depth, level) in levels.into_iter().enumerate() {
        merge.add_level(level, depth + first_depth);
    }
    merge.add_builtin(built, user_levels + first_depth);
    merge.finish()
}

impl Merge<'_> {
    fn add_level(&mut self, level: Level, depth: usize) {
        for declared in level.members {
            if declared.is_static != self.statik
                || !is_reachable(declared.access, depth, self.inside, self.subclass)
            {
                continue;
            }
            let is_method = declared.kind == SymbolKind::Function;
            match self.at.get(&(is_method, declared.folded.clone())) {
                Some(&found) if is_method => {
                    let member = &mut self.out[found];
                    // A declaration with the parameter list of a nearer one is
                    // the method it overrides or implements. The lists are
                    // compared with the class names resolved, each under the
                    // imports of the file that wrote it; a name that does not
                    // resolve is compared as written.
                    let same = declared.signature.params.as_deref().is_some_and(|params| {
                        let new = canonical_params(self.source, &declared.imports, params);
                        member
                            .signatures
                            .iter()
                            .zip(&self.declared_under[found])
                            .any(|(signature, imports)| {
                                signature.params.as_deref().is_some_and(|old| {
                                    canonical_params(self.source, imports, old) == new
                                })
                            })
                    });
                    if !same {
                        member.signatures.push(declared.signature);
                        self.declared_under[found].push(declared.imports);
                    }
                }
                // The nearest declaration of anything else wins.
                Some(_) => {}
                None => {
                    self.at.insert((is_method, declared.folded), self.out.len());
                    self.declared_under.push(vec![declared.imports]);
                    self.rows.push(SmallVec::new());
                    self.out.push(SurfaceMember {
                        name: declared.name,
                        kind: declared.kind,
                        access: declared.access,
                        is_static: declared.is_static,
                        declared_in: level.name.clone(),
                        declared_in_enum: level.is_enum,
                        signatures: vec![declared.signature],
                        builtin_rows: 0,
                        origin: declared.origin,
                    });
                }
            }
        }
    }

    /// The built-in levels: the flattened surface of each type, nearest first, and then the
    /// tails that every surface shares, which give only a name that no level gave (as the
    /// resolve pass reads them: on a miss).
    fn add_builtin(&mut self, built: &BuiltinLevels, user_depth: usize) {
        let catalog = Catalog::shipped();
        let (statik, inside, subclass) = (self.statik, self.inside, self.subclass);
        // A name takes the kind of its first row that the access rule reaches, as the resolve
        // pass reads a batch of rows; the static rule is read after it.
        let reaches = |batch: &mut Batch, row: &MemberView<'_>, depth: usize| {
            let is_method = row.kind() == BuiltinMemberKind::Method;
            row.kind() != BuiltinMemberKind::Constructor
                && is_reachable(row.access(), depth, inside, subclass)
                && *batch.kinds.entry(row.name_id()).or_insert(is_method) == is_method
                && is_static_row(row) == statik
        };
        for (at, ty) in built.types.iter().enumerate() {
            // The first type is the class itself when `own`; every other level is a supertype.
            let depth = if built.own {
                at
            } else {
                user_depth.max(1) + at
            };
            let mut batch = Batch::default();
            for id in catalog.surface(*ty) {
                let row = catalog.member(id);
                self.named.insert(row.name_id());
                if reaches(&mut batch, &row, depth) {
                    self.add_row(&mut batch, &row, false);
                }
            }
        }
        let mut is_enum = built.user_enum;
        let mut is_flags = false;
        for ty in &built.types {
            let view = catalog.ty(*ty);
            is_enum |= view.kind() == ClassKind::Enum;
            is_flags |= view.is_flags_enum();
        }
        let depth = user_depth.max(1) + built.types.len();
        let mut tails: SmallVec<[Tail; 3]> = SmallVec::new();
        if is_enum {
            tails.push(Tail::Enum);
        }
        if is_flags {
            tails.push(Tail::FlagsEnum);
        }
        tails.push(Tail::Object);
        for tail in tails {
            let mut batch = Batch::default();
            for id in catalog.tail(tail) {
                let row = catalog.member(id);
                if reaches(&mut batch, &row, depth) && !self.named.contains(&row.name_id()) {
                    self.add_row(&mut batch, &row, true);
                }
            }
        }
    }

    /// The entry of the name of `row` with the kind `is_method`, whichever level gave it.
    fn find(&self, is_method: bool, row: &MemberView<'_>) -> Option<usize> {
        if let Some(found) = self.at_row.get(&(is_method, row.name_id())) {
            return Some(*found);
        }
        if self.at.is_empty() {
            return None;
        }
        self.at
            .get(&(is_method, row.name().to_ascii_lowercase()))
            .copied()
    }

    /// Add the built-in row `row` to the entry of its name. A method of the same name as a
    /// nearer one is an overload, unless it has the parameter types of a nearer declaration (it
    /// is the method that one overrides). Any other member is hidden by the nearest one. A row
    /// of a tail gives only a name that no level gave before the tail.
    fn add_row(&mut self, batch: &mut Batch, row: &MemberView<'_>, tail: bool) {
        let is_method = row.kind() == BuiltinMemberKind::Method;
        let found = self.find(is_method, row);
        // A nearer declaration of the name with another kind hides the row.
        if found.is_none() && self.find(!is_method, row).is_some() {
            return;
        }
        if tail && found.is_some_and(|present| !batch.created.contains(&present)) {
            return;
        }
        let Some(found) = found else {
            self.create(batch, row);
            return;
        };
        if !is_method || self.rows[found].contains(&row.id()) {
            return;
        }
        let (signatures, rows) = batch.before(found, &self.out, &self.rows);
        let mut unclear = false;
        for signature in self.out[found].signatures.iter().take(signatures) {
            match signature.params.as_deref() {
                Some(decls) => match workspace_vs_builtin(decls, *row) {
                    Sameness::Same => return,
                    Sameness::Unclear => unclear = true,
                    Sameness::Different => {}
                },
                None => unclear = true,
            }
        }
        let catalog = Catalog::shipped();
        if self.rows[found]
            .iter()
            .take(rows)
            .any(|earlier| same_parameters(&catalog.member(*earlier), row))
        {
            return;
        }
        self.open |= unclear;
        self.rows[found].push(row.id());
    }

    /// A new entry for `row`.
    fn create(&mut self, batch: &mut Batch, row: &MemberView<'_>) {
        let catalog = Catalog::shipped();
        let owner = catalog.ty(row.owner());
        let is_static = is_static_row(row);
        let at = self.out.len();
        self.at_row
            .insert((row.kind() == BuiltinMemberKind::Method, row.name_id()), at);
        batch.created.insert(at);
        batch.seen.insert(at, (0, 0));
        self.declared_under.push(Vec::new());
        self.rows.push(SmallVec::from_elem(row.id(), 1));
        self.out.push(SurfaceMember {
            name: row.name().to_string(),
            kind: match row.kind() {
                BuiltinMemberKind::Method => SymbolKind::Function,
                BuiltinMemberKind::Event => SymbolKind::Event,
                BuiltinMemberKind::Variable => SymbolKind::Variable,
                BuiltinMemberKind::Property
                | BuiltinMemberKind::EnumValue
                | BuiltinMemberKind::Constructor => SymbolKind::Property,
            },
            access: row.access(),
            is_static,
            declared_in: owner.name().to_string(),
            declared_in_enum: owner.kind() == ClassKind::Enum && is_static,
            signatures: Vec::new(),
            builtin_rows: 1,
            origin: MemberOrigin::Builtin(row.id()),
        });
    }

    fn finish(mut self) -> (Vec<SurfaceMember>, bool) {
        for (member, rows) in self.out.iter_mut().zip(&self.rows) {
            member.builtin_rows = u16::try_from(rows.len()).unwrap_or(u16::MAX);
        }
        (self.out, self.open)
    }
}

/// The rows of one level of the built-in catalog that are merged together: the surface of a
/// type has hidden each row that another row of it overrides, so a row is compared only with
/// what an earlier level gave.
#[derive(Default)]
struct Batch {
    /// For each entry that the batch touched: the signatures and rows it had before.
    seen: FxHashMap<usize, (usize, usize)>,
    /// The entries that the batch made.
    created: FxHashSet<usize>,
    /// For each name of the batch: whether its first row that the access rule reaches is a
    /// method.
    kinds: FxHashMap<BuiltinNameId, bool>,
}

impl Batch {
    fn before(
        &mut self,
        entry: usize,
        out: &[SurfaceMember],
        rows: &[SmallVec<[BuiltinMemberId; 1]>],
    ) -> (usize, usize) {
        *self
            .seen
            .entry(entry)
            .or_insert_with(|| (out[entry].signatures.len(), rows[entry].len()))
    }
}

/// Whether a row belongs to the type name and not to a value: a static member, and an enum
/// value, which is a static property of its type.
fn is_static_row(row: &MemberView<'_>) -> bool {
    row.is_static() || row.kind() == BuiltinMemberKind::EnumValue
}

/// Whether two rows have the parameters of one list: the same modes and types.
fn same_parameters(a: &MemberView<'_>, b: &MemberView<'_>) -> bool {
    let (mut a, mut b) = (a.params(), b.params());
    a.len() == b.len()
        && a.all(|x: BuiltinParam| b.next().is_some_and(|y| x.mode == y.mode && x.ty == y.ty))
}

/// The rows of a shared tail, from the types that own them: the members of
/// `Progress.Lang.Object`, and the implicit methods of an enum and of a flags enum. The oracle
/// of the tests of `Catalog::tail` and `Catalog::tail_named`, which read the column of the tails.
#[cfg(test)]
pub(crate) fn tail_rows(
    catalog: &'static Catalog<'static>,
    tail: Tail,
) -> impl Iterator<Item = BuiltinMemberId> {
    let owner = match tail {
        Tail::Object => object_type(),
        Tail::Enum => catalog.type_named("Progress.Lang", "Enum"),
        Tail::FlagsEnum => catalog.type_named("Progress.Lang", "FlagsEnum"),
    };
    let implicit = tail != Tail::Object;
    owner
        .into_iter()
        .flat_map(move |owner| catalog.ty(owner).own_members())
        .filter(move |id| {
            let row = catalog.member(*id);
            row.is_implicit() == implicit
                && (implicit || row.kind() != BuiltinMemberKind::Constructor)
        })
}

#[cfg(test)]
#[path = "surface_builtin_tests.rs"]
mod builtin_tests;
